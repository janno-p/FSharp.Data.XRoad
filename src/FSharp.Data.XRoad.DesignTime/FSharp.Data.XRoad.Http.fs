module internal FSharp.Data.XRoad.Http

open System
open System.Collections.Generic
open System.IO
open System.Net.Http
open System.Net.Security
open System.Security.Cryptography
open System.Security.Cryptography.X509Certificates
open System.Text
open System.Threading
open System.Xml
open System.Xml.Linq

// An origin identifies the server without exposing user info, paths or query strings.
let origin (uri: Uri) =
    uri.GetComponents(UriComponents.SchemeAndServer, UriFormat.UriEscaped)

type Origin = private Origin of scheme: string * host: string * port: int

let isHttp (uri: Uri) = uri.Scheme = "http" || uri.Scheme = "https"

// Uri rewrites some hostnames (e.g. loopback to localhost) and IDN conversion
// drops some characters. Require the original host to match the wire address.
let hasExactHost (uri: Uri) =
    let text = uri.OriginalString.Trim()
    let prefix = uri.Scheme + "://"
    if not (text.StartsWith(prefix, StringComparison.OrdinalIgnoreCase)) then false
    else
        let authority = text.Substring(prefix.Length).Split([| '/'; '\\'; '?'; '#' |], 2)[0]
        let address = authority.Substring(authority.LastIndexOf('@') + 1)
        let host = address.Split(':')[0]
        let invalidCharacter c =
            Char.IsControl(c) || Char.IsWhiteSpace(c) || Char.GetUnicodeCategory(c) = Globalization.UnicodeCategory.Format
        match uri.HostNameType with
        | _ when address |> Seq.exists invalidCharacter -> false
        | UriHostNameType.IPv6 ->
            // .NET Framework can discard a prefix such as /64 inside the brackets.
            // The unmodified authority must contain the complete, unscoped literal.
            let close = address.IndexOf(']')
            close > 1 && address[0] = '[' && not (address.Contains("%"))
            && (close = address.Length - 1 || address[close + 1] = ':')
            && (Net.IPAddress.TryParse(address.Substring(1, close - 1)) |> fst)
        | UriHostNameType.IPv4 -> host = uri.Host
        | UriHostNameType.Dns ->
            try
                let idn = Globalization.IdnMapping(UseStd3AsciiRules = true)
                let ascii = idn.GetAscii(host)
                // Each DNS label can independently use Unicode or Punycode.
                // Compare exact lower-case forms. Upper-case folding would equate µ with μ.
                let labels = host.Normalize().ToLowerInvariant().Split('.')
                let encoded = ascii.ToLowerInvariant().Split('.')
                let matches (label: string) (wire: string) =
                    if wire.StartsWith("xn--", StringComparison.Ordinal) then
                        let unicode = idn.GetUnicode(wire)
                        label = wire || label = unicode.ToLowerInvariant()
                    else label = wire
                ascii.Equals(uri.IdnHost, StringComparison.OrdinalIgnoreCase)
                && labels.Length = encoded.Length
                && Array.forall2 matches labels encoded
            with
            | :? ArgumentException | :? UriFormatException -> false
        | _ -> false

let private originKey (uri: Uri) =
    if isHttp uri && not (hasExactHost uri) then
        invalidOp "Invalid HTTP host. Specify the exact DNS name or IP address without aliases or hidden characters."
    Origin(uri.Scheme, uri.IdnHost, uri.Port)

type TrustedCertificate = private TrustedCertificate of Origin * string

let trustedCertificate (uri: Uri) (value: string) =
    if String.IsNullOrEmpty(value) then None
    else
        let digits =
            match value.Split(':') with
            | pairs when pairs.Length = 32 && pairs |> Array.forall (fun pair -> pair.Length = 2) -> String.concat "" pairs
            | _ -> value
        if digits.Length <> 64 || not (Seq.forall Uri.IsHexDigit digits) then
            invalidOp "Invalid TrustedServerCertificateSha256. Use 64 hexadecimal digits, optionally in pairs separated by colons."
        if uri.Scheme <> "https" then
            invalidOp "TrustedServerCertificateSha256 requires an HTTPS address."
        Some (TrustedCertificate(originKey uri, digits.ToUpperInvariant()))

let private matchesSelfSigned (certificate: X509Certificate2) (chain: X509Chain) fingerprint =
    let now = DateTime.UtcNow
    let matchesFingerprint () =
        use sha256 = SHA256.Create()
        BitConverter.ToString(sha256.ComputeHash(certificate.RawData)).Replace("-", "") = fingerprint
    // Let the platform validate the signature, usage and name. Only an untrusted
    // root on a single, self-issued certificate can qualify for the exception.
    not (isNull chain) && chain.ChainElements.Count = 1
    && chain.ChainStatus.Length = 1 && chain.ChainStatus[0].Status = X509ChainStatusFlags.UntrustedRoot
    && certificate.SubjectName.RawData = certificate.IssuerName.RawData
    && certificate.NotBefore.ToUniversalTime() <= now && now <= certificate.NotAfter.ToUniversalTime()
    && matchesFingerprint ()

let private certificateHandler (TrustedCertificate(server, fingerprint)) =
    let handler = new HttpClientHandler()
    handler.ServerCertificateCustomValidationCallback <- fun request certificate chain errors ->
        match errors with
        | _ when isNull certificate -> false
        | SslPolicyErrors.None -> true
        | SslPolicyErrors.RemoteCertificateChainErrors ->
            originKey request.RequestUri = server && matchesSelfSigned certificate chain fingerprint
        | _ -> false
    handler

type SecurityServer(uri: Uri, ?trustedServerCertificateSha256: string) =
    member val Uri = uri
    member val Certificate = trustedCertificate uri (defaultArg trustedServerCertificateSha256 "")

type private DownloadPolicy =
    { Server: Origin option
      Additional: Set<Origin>
      Certificate: TrustedCertificate option }

let private serverOnly (server: SecurityServer) =
    { Server = Some (originKey server.Uri); Additional = Set.empty; Certificate = server.Certificate }

let parseSchemaOrigins (value: string) =
    let parse index (entry: string) =
        let entry = entry.Trim()
        let invalid () =
            invalidOp $"Invalid AllowedSchemaOrigins entry {index + 1}. Specify an HTTP or HTTPS origin such as https://schemas.example.org:8443 without credentials, path, query or fragment."
        match Uri.TryCreate(entry, UriKind.Absolute) with
        | true, uri when isHttp uri && uri.IsWellFormedOriginalString() ->
            // Uri normalizes paths like /a/.. and accepts an empty port or user info.
            let authority = entry.Substring(uri.Scheme.Length + 3)
            if authority.IndexOfAny([| '/'; '\\'; '@'; '?'; '#'; '%' |]) >= 0
               || authority.EndsWith(":", StringComparison.Ordinal) || uri.Port = 0 then
                invalid ()
            try originKey uri
            with :? InvalidOperationException -> invalid ()
        | _ -> invalid ()
    if String.IsNullOrEmpty(value) then Set.empty
    else value.Split(',') |> Array.mapi parse |> Set.ofArray

let isImplicitFileUri (uri: Uri) =
    uri.IsFile && not (uri.OriginalString.TrimStart().StartsWith("file:", StringComparison.OrdinalIgnoreCase))

let diagnosticReference (location: string) =
    // Extract the URI segment before decoding. A query or session value can contain a slash.
    let path = location.Split([| '?'; '#' |], 2)[0]
    let segment = path.Substring(path.LastIndexOfAny([| '/'; '\\' |]) + 1)
    let name = Uri.UnescapeDataString(segment).Split([| '?'; '#'; ';' |], 2)[0]
    if name <> "" && name |> Seq.forall (fun c -> Char.IsLetterOrDigit(c) || "._- ".Contains(string c)) then name
    else "(redacted)"

let diagnosticFileName (uri: Uri) =
    diagnosticReference (if isImplicitFileUri uri then uri.AbsoluteUri else uri.OriginalString)

let checkDowngrade context (source: Uri) (target: Uri) =
    if source.Scheme = "https" && target.Scheme = "http" then
        invalidOp $"{context}: refused an HTTPS downgrade to {origin target}."

// Compare the validated IDN host and escaped request target. Normalize
// only hex digits in percent escapes so e.g. %2f and / remain distinct.
let private percentEscape = Text.RegularExpressions.Regex("%[0-9a-fA-F]{2}")
let private requestKey (uri: Uri) =
    originKey uri, percentEscape.Replace(uri.PathAndQuery, fun escape -> escape.Value.ToUpperInvariant())

type private Redirects() =
    let visited = HashSet<Origin * string>()

    member _.IsInitial = visited.Count = 0

    member _.Visit(uri) =
        if not (visited.Add(requestKey uri)) then invalidOp "Detected a redirect cycle."

    member _.Target(uri: Uri, location: Uri) =
        if visited.Count > 5 then invalidOp "Too many redirects."
        if isNull location then invalidOp "The redirect has no valid Location."
        match Uri.TryCreate(uri, location) with
        | false, _ -> invalidOp "The redirect has no valid Location."
        | true, target ->
            checkDowngrade "redirect" uri target
            if target.UserInfo <> "" then
                invalidOp $"Refused a redirect to {origin target} because the address contains credentials."
            target

let private xmlSettings () =
    // Keep internal declarations compatible with XDocument.Load, but never resolve external entities.
    XmlReaderSettings(XmlResolver = null, DtdProcessing = DtdProcessing.Parse, MaxCharactersFromEntities = 10_000_000L)

let private loadXml (stream: Stream) =
    use reader = XmlReader.Create(stream, xmlSettings ())
    XDocument.Load(reader, LoadOptions.SetLineInfo)

/// A parsed description can be shared only while its local inputs still match.
/// Hash the bytes the XML reader consumes, including nested schemas.
type LocalInputs() =
    let files = ResizeArray<string * byte[]>()

    member _.Read(path, stream: Stream) =
        use digest = SHA256.Create()
        use input = new CryptoStream(stream, digest, CryptoStreamMode.Read)
        let document = loadXml input
        files.Add(path, digest.Hash)
        document

    member _.IsCurrent =
        files |> Seq.forall (fun (path, expected) ->
            try
                use stream = File.OpenRead(path)
                use digest = SHA256.Create()
                digest.ComputeHash(stream) = expected
            // Reload through the original resolver for a safe, contextual error.
            with :? IOException | :? UnauthorizedAccessException -> false)

let private loadXmlText text =
    use content = new StringReader(text)
    use reader = XmlReader.Create(content, xmlSettings ())
    XDocument.Load(reader, LoadOptions.SetLineInfo)

let private loadEnvelope contentType body =
    let envelope =
        try MultipartMessage.read contentType body |> fst
        with
        | Failure _ | :? FormatException -> invalidOp "Invalid multipart response."
    MimeXml.readText envelope |> loadXmlText

type private Request =
    | Get
    | ListMethods of byte[]
    | GetWsdl of XRoadMemberIdentifier * XRoadServiceIdentifier

type private ListMethodsRequest(uri: Uri, body: byte[]) as this =
    inherit HttpRequestMessage(HttpMethod.Post, uri)
    do
        this.Headers.Add("SOAPAction", "")
        this.Content <- new ByteArrayContent(body)
        this.Content.Headers.ContentType <- Headers.MediaTypeHeaderValue.Parse("text/xml; charset=UTF-8")

let private xmlSizeLimit = 32L * 1024L * 1024L

let private checkSize size =
    if size > xmlSizeLimit then invalidOp "The response exceeds the 32 MiB size limit."

let private readResponse (response: HttpResponseMessage) (token: CancellationToken) parse = task {
    let contentType = Protocol.HttpClientTransport.contentType response.Content
    checkSize (response.Content.Headers.ContentLength.GetValueOrDefault())
    // On .NET Framework a pending stream read may ignore cancellation until the response is closed.
    use registration = token.Register(fun () -> response.Dispose())
    use! stream = response.Content.ReadAsStreamAsync().ConfigureAwait(false)
    use buffer = new MemoryStream()
    // A chunked response can omit Content-Length or send a conflicting value.
    let chunk = Array.zeroCreate<byte> 81920
    let mutable reading = true
    while reading do
        let! count = stream.ReadAsync(chunk, 0, chunk.Length, token).ConfigureAwait(false)
        if count = 0 then reading <- false
        else
            checkSize (buffer.Length + int64 count)
            buffer.Write(chunk, 0, count)
    token.ThrowIfCancellationRequested()
    buffer.Position <- 0L
    return parse contentType buffer
}

// GetWsdlAsync buffers successful responses. Count the actual XML bytes first:
// HttpContent.LoadIntoBufferAsync reports overflow as a generic transport failure.
let private bufferWsdlXml (response: HttpResponseMessage) token = task {
    let content = response.Content
    let contentType = Protocol.HttpClientTransport.contentType content
    if not (MultipartMessage.isMultipartRelated contentType) then
        let copy _ (buffer: MemoryStream) =
            new ByteArrayContent(buffer.GetBuffer(), 0, int buffer.Length)
        let! buffered = (readResponse response token copy).ConfigureAwait(false)
        buffered.Headers.TryAddWithoutValidation("Content-Type", contentType) |> ignore
        response.Content <- buffered
        content.Dispose()
}

type private Response = Redirect of Uri | Document of XDocument

// Meta services may only replay the original SOAP message on a same-origin 307 or 308.
// Enforce this below HttpClient so the shared GetWsdlAsync call uses the provider's rules.
type private ProviderHandler(inner: HttpClientHandler) =
    inherit DelegatingHandler(inner)

    member private _.Send(request, token) = base.SendAsync(request, token)

    override this.SendAsync(request, token) =
        if request.Method <> HttpMethod.Post then base.SendAsync(request, token)
        else task {
            request.Headers.Add("Accept", "application/xml, text/xml, multipart/related, */*;q=0.1")
            let server = originKey request.RequestUri
            let redirects = Redirects()
            let mutable result = null
            while isNull result do
                let uri = request.RequestUri
                redirects.Visit(uri)
                let! response = this.Send(request, token).ConfigureAwait(false)
                try
                    match int response.StatusCode with
                    | 307 | 308 ->
                        let target = redirects.Target(uri, response.Headers.Location)
                        if originKey target <> server then
                            invalidOp $"Refused a redirect to {origin target} outside the permitted origins."
                        request.RequestUri <- target
                    | _ when response.IsSuccessStatusCode ->
                        // listMethods streams its response through the bounded reader below.
                        if not (request :? ListMethodsRequest) then
                            do! (bufferWsdlXml response token).ConfigureAwait(false)
                        result <- response
                    | status -> invalidOp $"HTTP {status}."
                finally
                    if isNull result then response.Dispose()
            return result
        }

let private send (client: HttpClient) (token: CancellationToken) requestKind (uri: Uri) =
    let sendDocument (request: HttpRequestMessage) parse =
        use response = client.SendAsync(request, HttpCompletionOption.ResponseHeadersRead, token).GetAwaiter().GetResult()
        match int response.StatusCode with
        | 301 | 302 | 303 | 307 | 308 -> Redirect response.Headers.Location
        | _ when response.IsSuccessStatusCode -> Document ((readResponse response token parse).GetAwaiter().GetResult())
        | status -> invalidOp $"HTTP {status}."
    match requestKind with
    | Get ->
        use request = new HttpRequestMessage(HttpMethod.Get, uri)
        request.Headers.Add("Accept", "application/xml, text/xml, application/wsdl+xml, */*;q=0.1")
        sendDocument request (fun _ buffer -> loadXml buffer)
    | ListMethods bytes ->
        use request = new ListMethodsRequest(uri, bytes)
        sendDocument request (fun contentType buffer -> loadEnvelope contentType (buffer.ToArray()))
    | GetWsdl (clientId, serviceId) ->
        let readSoap read =
            try read ()
            with
            | :? XmlException -> reraise ()
            // SOAP faults and parsing errors can contain private response data.
            | _ -> invalidOp "Invalid getWsdl SOAP response."
        let pending = MetaServices.Runtime.getWsdlAsync client uri clientId serviceId token readSoap
        Document (loadXmlText (pending.GetAwaiter().GetResult()))

let private buildListMethodsRequest (client: XRoadMemberIdentifier) (service: XRoadServiceIdentifier) =
    use stream = new MemoryStream()
    use writer = XmlWriter.Create(stream, XmlWriterSettings(Encoding = UTF8Encoding(false)))
    writer.WriteStartDocument()
    writer.WriteStartElement("soapenv", "Envelope", XmlNamespace.SoapEnv)
    writer.WriteAttributeString("xmlns", "soapenv", XmlNamespace.Xmlns, XmlNamespace.SoapEnv)
    writer.WriteAttributeString("xmlns", "xro", XmlNamespace.Xmlns, XmlNamespace.XRoad)
    writer.WriteAttributeString("xmlns", "iden", XmlNamespace.Xmlns, XmlNamespace.XRoadIdentifiers)
    writer.WriteStartElement("Header", XmlNamespace.SoapEnv)
    writer.WriteElementString("protocolVersion", XmlNamespace.XRoad, "4.0")
    writer.WriteElementString("id", XmlNamespace.XRoad, getUUID())
    writer.WriteStartElement("service", XmlNamespace.XRoad)
    writer.WriteAttributeString("objectType", XmlNamespace.XRoadIdentifiers, service.ObjectId)
    writer.WriteElementString("xRoadInstance", XmlNamespace.XRoadIdentifiers, service.Owner.XRoadInstance)
    writer.WriteElementString("memberClass", XmlNamespace.XRoadIdentifiers, service.Owner.MemberClass)
    writer.WriteElementString("memberCode", XmlNamespace.XRoadIdentifiers, service.Owner.MemberCode)
    service.Owner.SubsystemCode |> strToOption |> Option.iter (fun code -> writer.WriteElementString("subsystemCode", XmlNamespace.XRoadIdentifiers, code))
    writer.WriteElementString("serviceCode", XmlNamespace.XRoadIdentifiers, service.ServiceCode)
    service.ServiceVersion |> strToOption |> Option.iter (fun version -> writer.WriteElementString("serviceVersion", XmlNamespace.XRoadIdentifiers, version))
    writer.WriteEndElement()
    writer.WriteStartElement("client", XmlNamespace.XRoad)
    writer.WriteAttributeString("objectType", XmlNamespace.XRoadIdentifiers, client.ObjectId)
    writer.WriteElementString("xRoadInstance", XmlNamespace.XRoadIdentifiers, client.XRoadInstance)
    writer.WriteElementString("memberClass", XmlNamespace.XRoadIdentifiers, client.MemberClass)
    writer.WriteElementString("memberCode", XmlNamespace.XRoadIdentifiers, client.MemberCode)
    client.SubsystemCode |> strToOption |> Option.iter (fun code -> writer.WriteElementString("subsystemCode", XmlNamespace.XRoadIdentifiers, code))
    writer.WriteEndElement()
    writer.WriteEndElement()
    writer.WriteStartElement("Body", XmlNamespace.SoapEnv)
    writer.WriteElementString(service.ServiceCode, XmlNamespace.XRoad, "")
    writer.WriteEndElement()
    writer.WriteEndElement()
    writer.WriteEndDocument()
    writer.Flush()
    stream.ToArray()

type XRoadMember = { Code: string; Name: string; Subsystems: string list }
type XRoadMemberClass = { Name: string; Members: XRoadMember list }

let private required (parent: XContainer) ns name =
    match parent.Element(XName.Get(name, ns)) with
    | null -> invalidOp $"Missing {name} in the security server response."
    | node -> node

let private identifier parent name = (required parent XmlNamespace.XRoadIdentifiers name).Value

let private parseProducers (doc: XDocument) =
    let root = required doc XmlNamespace.XRoad "clientList"
    // Data structures to support recomposition to records.
    let subsystems = Dictionary<string * string, ISet<string>>()
    let members = Dictionary<string, ISet<string * string>>()
    // Collect data about members and subsystems.
    root.Elements(XName.Get("member", XmlNamespace.XRoad))
    |> Seq.iter (fun element ->
        let id = required element XmlNamespace.XRoad "id"
        let memberClass = identifier id "memberClass"
        let memberCode = identifier id "memberCode"
        match id.Attribute(XName.Get("objectType", XmlNamespace.XRoadIdentifiers)) |> Option.ofObj |> Option.map _.Value with
        | Some "MEMBER" ->
            let name = (required element XmlNamespace.XRoad "name").Value
            match members.TryGetValue(memberClass) with
            | true, lst -> lst.Add(name, memberCode) |> ignore
            | false, _ -> members.Add(memberClass, SortedSet<_>([name, memberCode]))
        | Some "SUBSYSTEM" ->
            let subsystemCode = identifier id "subsystemCode"
            match subsystems.TryGetValue((memberClass, memberCode)) with
            | true, lst -> lst.Add(subsystemCode) |> ignore
            | false, _ -> subsystems.Add((memberClass, memberCode), SortedSet<_>([subsystemCode]))
        | _ -> invalidOp "Unexpected object type in listClients.")
    // Compose records from previously collected data.
    members
    |> Seq.map (fun kvp ->
        { Name = kvp.Key
          Members = kvp.Value
                    |> Seq.map (fun (name,code) ->
                        { Code = code
                          Name = name
                          Subsystems =
                            match subsystems.TryGetValue((kvp.Key, code)) with
                            | true, lst -> lst |> Seq.toList
                            | false, _ -> [] })
                    |> Seq.toList })
    |> Seq.sortBy _.Name
    |> Seq.toList

let private parseCentralServices (doc: XDocument) =
    let root = required doc XmlNamespace.XRoad "centralServiceList"
    // Collect data about available central services.
    root.Elements(XName.Get("centralService", XmlNamespace.XRoad))
    |> Seq.map (fun service -> identifier service "serviceCode")
    |> Seq.sortBy id
    |> Seq.toList

let private parseMethods (doc: XDocument) =
    let envelope = required doc XmlNamespace.SoapEnv "Envelope"
    let body = required envelope XmlNamespace.SoapEnv "Body"
    let response = required body XmlNamespace.XRoad "listMethodsResponse"
    response.Elements(XName.Get("service", XmlNamespace.XRoad))
    |> Seq.map (fun service ->
        XRoadServiceIdentifier(
            XRoadMemberIdentifier(
                identifier service "xRoadInstance",
                identifier service "memberClass",
                identifier service "memberCode",
                service.Element(XName.Get("subsystemCode", XmlNamespace.XRoadIdentifiers)) |> Option.ofObj |> Option.map _.Value |> Option.defaultValue ""
            ),
            identifier service "serviceCode",
            service.Element(XName.Get("serviceVersion", XmlNamespace.XRoadIdentifiers)) |> Option.ofObj |> Option.map _.Value |> Option.defaultValue ""
        )
    )
    |> Seq.toList

// Overlapping loads share this state until the last one finishes, even if
// another key has evicted their result in the meantime.
type private PendingLoads =
    { mutable Count: int
      mutable LastRefresh: int64 }

/// Keep only successful results. Downloads run outside the lock so unrelated
/// requests and disposal never wait for a slow server.
type BoundedCache<'Key, 'Value when 'Key: equality>(capacity: int) =
    let entries = Dictionary<'Key, int64 * 'Value>()
    let pending = Dictionary<'Key, PendingLoads>()
    let mutable sequence = 0L
    let mutable closed = false

    member this.GetValidOrLoad key refresh isCurrent load =
        let lookup =
            lock entries (fun () ->
                if closed then raise (ObjectDisposedException("provider"))
                match entries.TryGetValue(key) with
                | true, (_, value) when not refresh -> Choice1Of2 value
                | _ ->
                    let loads =
                        match pending.TryGetValue(key) with
                        | true, loads -> loads
                        | _ ->
                            let loads = { Count = 0; LastRefresh = 0L }
                            pending.Add(key, loads)
                            loads
                    loads.Count <- loads.Count + 1
                    sequence <- sequence + 1L
                    let eligibleAfter = if refresh then sequence else loads.LastRefresh
                    Choice2Of2 (loads, sequence, eligibleAfter))
        match lookup with
        | Choice1Of2 value ->
            if isCurrent value then value
            else this.GetValidOrLoad key true isCurrent load
        | Choice2Of2 (loads, started, eligibleAfter) ->
            try
                let value = load ()
                // A concurrent publication is also a cache hit. Validate it
                // outside the lock and replace only the version we checked.
                let rec publish invalidVersion =
                    let concurrent =
                        lock entries (fun () ->
                            match entries.TryGetValue(key) with
                            | true, (version, current) when not refresh && version <> invalidVersion ->
                                Some (version, current)
                            | _ when closed || loads.LastRefresh > eligibleAfter -> None
                            | _ ->
                                if refresh then loads.LastRefresh <- started
                                if entries.Count >= capacity && not (entries.ContainsKey(key)) then
                                    let oldest = entries |> Seq.minBy (fun entry -> fst entry.Value)
                                    entries.Remove(oldest.Key) |> ignore
                                entries[key] <- started, value
                                None)
                    match concurrent with
                    | None -> value
                    | Some (_, current) when isCurrent current -> current
                    | Some (version, _) -> publish version
                publish 0L
            finally
                lock entries (fun () ->
                    loads.Count <- loads.Count - 1
                    if loads.Count = 0 then pending.Remove(key) |> ignore)

    member this.GetOrLoad key refresh load =
        this.GetValidOrLoad key refresh (fun _ -> true) load

    member _.Close() =
        lock entries (fun () ->
            closed <- true
            pending.Clear()
            entries.Clear())

/// A single deadline covers all redirects and the response body.
type Client(?timeout: TimeSpan, ?handler: HttpClientHandler) =
    let timeout = defaultArg timeout (TimeSpan.FromSeconds(10.))
    let lifetime = new CancellationTokenSource()
    let makeClient (handler: HttpClientHandler) =
        handler.AllowAutoRedirect <- false
        handler.UseCookies <- false
        // The linked deadline below covers every hop and the body, even after headers arrive.
        new HttpClient(new ProviderHandler(handler), Timeout = Timeout.InfiniteTimeSpan)
    let client = makeClient (handler |> Option.defaultWith (fun () -> new HttpClientHandler()))
    // Additional origins never inherit the server handler's credentials or certificate exceptions.
    let additionalClient = makeClient (new HttpClientHandler())
    let maxCachedLists = 8
    let producers = BoundedCache<_, XRoadMemberClass list>(maxCachedLists)
    let centralServices = BoundedCache<_, string list>(maxCachedLists)
    let methods = BoundedCache<_, XRoadServiceIdentifier list>(maxCachedLists)

    let uncached _ load = load ()

    let download (operation: string) (uri: Uri) request getOrLoad policy =
        if not (isHttp uri) then
            invalidOp $"{operation} requires an HTTP or HTTPS address."
        let mutable current = uri
        let context () = $"{operation} at {origin current}"
        if uri.UserInfo <> "" then invalidOp $"{context ()}: credentials in the address are not supported."
        use deadline = CancellationTokenSource.CreateLinkedTokenSource(lifetime.Token, CancellationToken.None)
        deadline.CancelAfter(timeout)
        // A connection opened under an exception must never return to the default pool.
        use trustedClient =
            match policy.Certificate with
            | Some certificate -> makeClient (certificateHandler certificate)
            | None -> null
        let redirects = Redirects()
        let rec follow target =
            let key = originKey target
            let transport =
                if policy.Server = Some key then (if isNull trustedClient then client else trustedClient)
                elif policy.Additional.Contains(key) then additionalClient
                elif redirects.IsInitial then invalidOp "To permit this origin, add it to AllowedSchemaOrigins."
                else invalidOp $"Refused a redirect to {origin target} outside the permitted origins."
            getOrLoad target (fun () ->
                redirects.Visit(target)
                current <- target
                match send transport deadline.Token request target with
                | Redirect location -> follow (redirects.Target(target, location))
                | Document document -> target, document)
        try follow uri
        with
        | _ when lifetime.IsCancellationRequested -> raise (OperationCanceledException($"{context ()}: download cancelled."))
        | _ when deadline.IsCancellationRequested -> raise (TimeoutException($"{context ()}: download timed out."))
        | :? HttpRequestException | :? IOException ->
            let hint = if current.Scheme = "https" then " Check the server's TLS certificate and connectivity." else ""
            raise (HttpRequestException($"{context ()}: request failed.{hint}"))
        | :? XmlException as e -> invalidOp $"{context ()}: invalid XML at line {e.LineNumber}, column {e.LinePosition}."
        | :? InvalidOperationException as e -> invalidOp $"{context ()}: {e.Message}"

    let discover policy operation uri request parse =
        let _, doc = download operation uri request uncached policy
        if doc.Root.Name = XName.Get("Envelope", XmlNamespace.SoapEnv) then
            let soapBody = required doc.Root XmlNamespace.SoapEnv "Body"
            if not (isNull (soapBody.Element(XName.Get("Fault", XmlNamespace.SoapEnv)))) then
                invalidOp $"{operation} at {origin uri}: the security server returned a SOAP fault."
        parse doc

    let getList (cache: BoundedCache<_, 'a>) operation (server: SecurityServer) (instance: string) refresh parse =
        let policy = serverOnly server
        let address = Uri(server.Uri, $"{operation}?xRoadInstance={Uri.EscapeDataString(instance)}")
        let key = address.AbsoluteUri, server.Certificate
        cache.GetOrLoad key refresh (fun () -> discover policy operation address Get parse)

    let loadDocument getOrLoad policy (localInputs: LocalInputs option) name (uri: Uri) =
        if uri.IsFile then
            let path = uri.LocalPath
            if uri.IsUnc || uri.Host <> "" || path.StartsWith("//", StringComparison.Ordinal) || path.StartsWith(@"\\", StringComparison.Ordinal) then
                let server = if uri.Host = "" then "" else $" on `{uri.Host}`"
                invalidOp $"{name} cannot be read from a network share{server}. Specify a local file."
            // Reuse the file across queries and fragments, retaining the original URI for diagnostics.
            let file = Uri(path)
            getOrLoad file (fun () ->
                try
                    use stream = File.OpenRead(path)
                    match localInputs with
                    | Some inputs -> uri, inputs.Read(path, stream)
                    | None -> uri, loadXml stream
                with
                | :? IOException | :? UnauthorizedAccessException | :? ArgumentException | :? NotSupportedException ->
                    invalidOp $"{name}: cannot read local file `{diagnosticFileName uri}`. Check its path and permissions."
                | :? XmlException as e ->
                    invalidOp $"{name}: invalid XML in `{diagnosticFileName uri}` at line {e.LineNumber}, column {e.LinePosition}.")
        else download name uri Get getOrLoad policy

    member _.ListClients server instance refresh =
        getList producers "listClients" server instance refresh parseProducers

    member _.ListCentralServices server instance refresh =
        getList centralServices "listCentralServices" server instance refresh parseCentralServices

    member _.ListMethods server clientId producerId refresh =
        let policy = serverOnly server
        let memberKey (id: XRoadMemberIdentifier) =
            id.XRoadInstance, id.MemberClass, id.MemberCode, id.SubsystemCode
        let key = server.Uri.OriginalString, server.Certificate, memberKey clientId, memberKey producerId
        methods.GetOrLoad key refresh (fun () ->
            let service = XRoadServiceIdentifier(producerId, "listMethods")
            discover policy service.ServiceCode server.Uri (ListMethods(buildListMethodsRequest clientId service)) parseMethods)

    member _.GetWsdl (server: SecurityServer) clientId serviceId =
        download "getWsdl" server.Uri (GetWsdl(clientId, serviceId)) uncached (serverOnly server) |> snd

    member _.LoadDocument name uri = loadDocument uncached (serverOnly (SecurityServer uri)) None name uri

    /// Share a document under every redirect URI for the duration of one generation.
    member _.CreateDocumentLoader(?source: Uri, ?allowedSchemaOrigins: Set<Origin>, ?certificate: TrustedCertificate, ?localInputs: LocalInputs) =
        // Only the original WSDL or security server contributes an implicit origin.
        let policy =
            { Server = source |> Option.filter (fun uri -> not uri.IsFile) |> Option.map originKey
              Additional = defaultArg allowedSchemaOrigins Set.empty
              Certificate = certificate }
        let documents = Dictionary<_, Uri * XDocument>()
        let getOrLoad (uri: Uri) load =
            let key = if uri.IsFile then Choice1Of2 uri else Choice2Of2 (requestKey uri)
            match documents.TryGetValue(key) with
            | true, result -> result
            | _ ->
                let result = load ()
                documents[key] <- result
                result
        fun name uri ->
            // A local intermediate schema cannot relax the original HTTPS requirement.
            source |> Option.iter (fun initial -> checkDowngrade name initial uri)
            loadDocument getOrLoad policy localInputs name uri

    interface IDisposable with
        member _.Dispose() =
            if not lifetime.IsCancellationRequested then
                lifetime.Cancel()
                client.Dispose()
                additionalClient.Dispose()
                lifetime.Dispose()
                producers.Close()
                centralServices.Close()
                methods.Close()

/// A malformed URL can contain credentials. Never turn it into a file name.
let tryAbsoluteUri context (location: string) =
    match Uri.TryCreate(location, UriKind.Absolute) with
    | true, uri -> Some uri
    | _ ->
        let colon = if isNull location then -1 else location.IndexOf(':')
        let hasScheme = colon > 0 && Uri.CheckSchemeName(location.Substring(0, colon).Trim())
        if String.IsNullOrWhiteSpace(location) || hasScheme then
            invalidOp $"{context}: invalid location. Specify a file path or a valid URL."
        None

/// Relative WSDL file names belong to the compiler's project, even in a shared host.
let resolveUri (resolutionFolder: string) location =
    match tryAbsoluteUri "WSDL" location with
    | Some uri -> uri
    | None when String.IsNullOrEmpty(resolutionFolder) ->
        invalidOp "Resolving a relative WSDL file requires a compiler resolution folder."
    | None -> Uri(Path.Combine(resolutionFolder, location), UriKind.Absolute)
