module internal FSharp.Data.XRoad.Http

open System
open System.Collections.Generic
open System.IO
open System.Net.Http
open System.Text
open System.Threading
open System.Xml
open System.Xml.Linq

// An origin identifies the server without exposing user info, paths or query strings.
let origin (uri: Uri) =
    uri.GetComponents(UriComponents.SchemeAndServer, UriFormat.UriEscaped)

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

let private redirectTarget (uri: Uri) (location: Uri) =
    if isNull location then invalidOp "The redirect has no valid Location."
    match Uri.TryCreate(uri, location) with
    | false, _ -> invalidOp "The redirect has no valid Location."
    | true, target ->
        checkDowngrade "redirect" uri target
        if target.UserInfo <> "" then
            invalidOp $"Refused a redirect to {origin target} because the address contains credentials."
        if origin uri <> origin target then
            invalidOp $"Refused a redirect to {origin target} outside the original origin."
        target

let private loadXml (stream: Stream) =
    // Keep internal declarations compatible with XDocument.Load, but never resolve external entities.
    let settings = XmlReaderSettings(XmlResolver = null, DtdProcessing = DtdProcessing.Parse, MaxCharactersFromEntities = 10_000_000L)
    use reader = XmlReader.Create(stream, settings)
    XDocument.Load(reader, LoadOptions.SetLineInfo)

let private loadEnvelope (headers: Headers.HttpContentHeaders) (buffer: MemoryStream) =
    let contentType =
        match headers.TryGetValues("Content-Type") with
        | true, values -> Seq.head values
        | _ -> ""
    let envelope =
        try MultipartMessage.read contentType (buffer.ToArray()) |> fst
        with
        | Failure _ | :? FormatException -> invalidOp "Invalid multipart response."
    use content = new MemoryStream(envelope, false)
    loadXml content

let private readResponse (response: HttpResponseMessage) (token: CancellationToken) parse =
    let checkSize size =
        if size > 32L * 1024L * 1024L then invalidOp "The response exceeds the 32 MiB size limit."
    checkSize (response.Content.Headers.ContentLength.GetValueOrDefault())
    // On .NET Framework a pending stream read may ignore cancellation until the response is closed.
    use registration = token.Register(fun () -> response.Dispose())
    use stream = response.Content.ReadAsStreamAsync().GetAwaiter().GetResult()
    use buffer = new MemoryStream()
    // Chunked responses may omit Content-Length.
    let chunk = Array.zeroCreate<byte> 81920
    let rec copy () =
        let count = stream.ReadAsync(chunk, 0, chunk.Length, token).GetAwaiter().GetResult()
        if count > 0 then
            checkSize (buffer.Length + int64 count)
            buffer.Write(chunk, 0, count)
            copy ()
    copy ()
    token.ThrowIfCancellationRequested()
    buffer.Position <- 0L
    parse response.Content.Headers buffer

type private Request = Get | SoapPost of byte[]
type private Response = Redirect of Uri | Document of XDocument

let private send (client: HttpClient) (token: CancellationToken) requestKind (uri: Uri) =
    use request = new HttpRequestMessage(RequestUri = uri)
    let parse =
        match requestKind with
        | Get ->
            request.Method <- HttpMethod.Get
            request.Headers.Add("Accept", "application/xml, text/xml, application/wsdl+xml, */*;q=0.1")
            fun _ buffer -> loadXml buffer
        | SoapPost bytes ->
            request.Method <- HttpMethod.Post
            request.Headers.Add("Accept", "application/xml, text/xml, multipart/related, */*;q=0.1")
            request.Headers.Add("SOAPAction", "")
            request.Content <- new ByteArrayContent(bytes)
            request.Content.Headers.ContentType <- Headers.MediaTypeHeaderValue.Parse("text/xml; charset=UTF-8")
            loadEnvelope

    use response = client.SendAsync(request, HttpCompletionOption.ResponseHeadersRead, token).GetAwaiter().GetResult()
    match int response.StatusCode with
    // Only 307 and 308 preserve the method and SOAP body of a listMethods POST.
    | 301 | 302 | 303 when request.Method = HttpMethod.Get -> Redirect (redirectTarget uri response.Headers.Location)
    | 307 | 308 -> Redirect (redirectTarget uri response.Headers.Location)
    | _ when response.IsSuccessStatusCode -> Document (readResponse response token parse)
    | status -> invalidOp $"HTTP {status}."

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

/// One client per provider. A single deadline covers all redirects and the response body.
type Client(?timeout: TimeSpan, ?handler: HttpClientHandler) =
    let timeout = defaultArg timeout (TimeSpan.FromSeconds(10.))
    let lifetime = new CancellationTokenSource()
    let client =
        let handler = handler |> Option.defaultWith (fun () -> new HttpClientHandler())
        handler.AllowAutoRedirect <- false
        handler.UseCookies <- false
        // The linked deadline below covers every hop and the body, even after headers arrive.
        new HttpClient(handler, Timeout = Timeout.InfiniteTimeSpan)
    let maxCachedLists = 8
    let producers = Dictionary<string, XRoadMemberClass list>()
    let centralServices = Dictionary<string, string list>()

    let uncached _ load = load ()

    let download (operation: string) (uri: Uri) request getOrLoad =
        if uri.Scheme <> "http" && uri.Scheme <> "https" then
            invalidOp $"{operation} requires an HTTP or HTTPS address."
        let context = $"{operation} at {origin uri}"
        if uri.UserInfo <> "" then invalidOp $"{context}: credentials in the address are not supported."
        use deadline = CancellationTokenSource.CreateLinkedTokenSource(lifetime.Token, CancellationToken.None)
        deadline.CancelAfter(timeout)
        let visited = HashSet<Uri>()
        let rec follow remaining target =
            getOrLoad target (fun () ->
                if not (visited.Add(target)) then invalidOp "Detected a redirect cycle."
                match send client deadline.Token request target with
                | Redirect _ when remaining = 0 -> invalidOp "Too many redirects."
                | Redirect next -> follow (remaining - 1) next
                | Document document -> target, document)
        try follow 5 uri
        with
        | _ when lifetime.IsCancellationRequested -> raise (OperationCanceledException($"{context}: download cancelled."))
        | _ when deadline.IsCancellationRequested -> raise (TimeoutException($"{context}: download timed out."))
        | :? HttpRequestException | :? IOException ->
            let hint = if uri.Scheme = "https" then " Check the server's TLS certificate and connectivity." else ""
            raise (HttpRequestException($"{context}: request failed.{hint}"))
        | :? XmlException as e -> invalidOp $"{context}: invalid XML at line {e.LineNumber}, column {e.LinePosition}."
        | :? InvalidOperationException as e -> invalidOp $"{context}: {e.Message}"

    let discover operation uri request parse =
        let _, doc = download operation uri request uncached
        if doc.Root.Name = XName.Get("Envelope", XmlNamespace.SoapEnv) then
            let soapBody = required doc.Root XmlNamespace.SoapEnv "Body"
            if not (isNull (soapBody.Element(XName.Get("Fault", XmlNamespace.SoapEnv)))) then
                invalidOp $"{operation} at {origin uri}: the security server returned a SOAP fault."
        parse doc

    let getList (cache: Dictionary<string, 'a>) operation (uri: Uri) (instance: string) refresh parse =
        let address = Uri(uri, $"{operation}?xRoadInstance={Uri.EscapeDataString(instance)}")
        let key = address.AbsoluteUri
        match lock cache (fun () -> cache.TryGetValue(key)) with
        | true, result when not refresh -> result
        | _ ->
            let result = discover operation address Get parse
            lock cache (fun () ->
                // A refresh may have completed while this request was in flight.
                match cache.TryGetValue(key) with
                | true, current when not refresh -> current
                | _ when lifetime.IsCancellationRequested -> result
                | _ ->
                    if cache.Count >= maxCachedLists && not (cache.ContainsKey(key)) then
                        cache.Remove(Seq.head cache.Keys) |> ignore
                    cache[key] <- result
                    result)

    let loadDocument getOrLoad name (uri: Uri) =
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
                    uri, loadXml stream
                with
                | :? IOException | :? UnauthorizedAccessException | :? ArgumentException | :? NotSupportedException ->
                    invalidOp $"{name}: cannot read local file `{diagnosticFileName uri}`. Check its path and permissions."
                | :? XmlException as e ->
                    invalidOp $"{name}: invalid XML in `{diagnosticFileName uri}` at line {e.LineNumber}, column {e.LinePosition}.")
        else download name uri Get getOrLoad

    member _.ListClients uri instance refresh =
        getList producers "listClients" uri instance refresh parseProducers

    member _.ListCentralServices uri instance refresh =
        getList centralServices "listCentralServices" uri instance refresh parseCentralServices

    member _.ListMethods uri clientId producerId =
        let service = XRoadServiceIdentifier(producerId, "listMethods")
        discover service.ServiceCode uri (SoapPost (buildListMethodsRequest clientId service)) parseMethods

    member _.LoadDocument name uri = loadDocument uncached name uri

    /// Share a document under every redirect URI for the duration of one generation.
    member _.CreateDocumentLoader() =
        let documents = Dictionary<Uri, Uri * XDocument>()
        let getOrLoad uri load =
            match documents.TryGetValue(uri) with
            | true, result -> result
            | _ ->
                let result = load ()
                documents[uri] <- result
                result
        loadDocument getOrLoad

    interface IDisposable with
        member _.Dispose() =
            if not lifetime.IsCancellationRequested then
                lifetime.Cancel()
                client.Dispose()
                lifetime.Dispose()
                lock producers producers.Clear
                lock centralServices centralServices.Clear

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
