module internal FSharp.Data.XRoad.SoapServer

open System
open System.Collections.Concurrent
open System.IO
open System.Net
open System.Net.Http
open System.Net.Security
open System.Net.Sockets
open System.Security.Authentication
open System.Security.Cryptography.X509Certificates
open System.Text
open System.Threading.Tasks
open System.Xml.Linq

type Request = { Method: string; Path: string; Headers: string list; Body: byte[] }

let write (stream: Stream) (text: string) =
    let bytes = Encoding.ASCII.GetBytes(text)
    stream.Write(bytes, 0, bytes.Length)

let private readRequest (stream: Stream) =
    use reader = new BinaryReader(stream, Encoding.ASCII, leaveOpen = true)
    let readLine () =
        let line = StringBuilder()
        let mutable c = reader.ReadChar()
        while c <> '\n' do
            line.Append(c) |> ignore
            c <- reader.ReadChar()
        line.ToString().TrimEnd('\r')
    let request = readLine().Split(' ')
    let headers = Seq.initInfinite (fun _ -> readLine()) |> Seq.takeWhile ((<>) "") |> Seq.toList
    if headers |> List.exists (fun h -> h.Equals("Expect: 100-continue", StringComparison.OrdinalIgnoreCase)) then
        write stream "HTTP/1.1 100 Continue\r\n\r\n"
    let length =
        headers
        |> List.tryFind (fun h -> h.StartsWith("Content-Length:", StringComparison.OrdinalIgnoreCase))
        |> Option.map (fun h -> Int32.Parse(h.Substring("Content-Length:".Length)))
        |> Option.defaultValue 0
    { Method = request[0]; Path = request[1]; Headers = headers; Body = reader.ReadBytes(length) }

let respond (stream: Stream) contentType (body: byte[]) =
    write stream $"HTTP/1.1 200 OK\r\nContent-Type: {contentType}\r\nContent-Length: {body.Length}\r\nConnection: close\r\n\r\n"
    stream.Write(body, 0, body.Length)

// Send only the headers so the provider must check the length before reading the body.
let oversizedXml stream =
    write stream "HTTP/1.1 200 OK\r\nContent-Type: text/xml\r\nContent-Length: 2147483648\r\nConnection: close\r\n\r\n"

let waitForDisconnect (stream: Stream) =
    try
        if stream.ReadByte() <> -1 then failwith "Expected the client to disconnect."
    with
    | :? IOException as error ->
        match error.InnerException with
        | :? SocketException as socket when socket.SocketErrorCode = SocketError.ConnectionReset -> ()
        | _ -> reraise()

// Serve loopback requests on an ephemeral port, without an HTTP.sys reservation.
type Server private (handle: Request -> Stream -> unit, authenticate: (SslStream -> bool -> unit) option) =
    let listener = new TcpListener(IPAddress.Loopback, 0)
    // Concurrent fixtures can collide between binding an ephemeral port and listening.
    let rec start retries =
        try listener.Start()
        with :? SocketException as error ->
            listener.Stop()
            if retries > 0 && error.SocketErrorCode = SocketError.AddressAlreadyInUse then start (retries - 1)
            else reraise()
    do start 2
    let port = (listener.LocalEndpoint :?> IPEndPoint).Port
    let scheme = if authenticate.IsSome then "https" else "http"
    let requests = ConcurrentQueue<Request>()
    let mutable stopping = false

    let serve stream =
        let request = readRequest stream
        requests.Enqueue(request)
        handle request stream

    let run () =
        try
            while not stopping do
                use client = listener.AcceptTcpClient()
                client.ReceiveTimeout <- 5000
                use stream = client.GetStream()
                match authenticate with
                | None -> serve stream
                | Some handshake ->
                    use tls = new SslStream(stream)
                    // A client rejecting the certificate can disconnect before sending HTTP.
                    try
                        handshake tls requests.IsEmpty
                        serve tls
                    with
                    | :? AuthenticationException | :? IOException -> ()
        with
        | :? SocketException | :? ObjectDisposedException | :? InvalidOperationException when stopping -> ()

    let worker = Task.Factory.StartNew(Action run, TaskCreationOptions.LongRunning)

    new (handle, ?certificate: X509Certificate2, ?nextCertificate: X509Certificate2) =
        let handshake cert (tls: SslStream) first =
            let selected = if first then cert else defaultArg nextCertificate cert
            tls.AuthenticateAsServer(selected, false, SslProtocols.Tls12, false)
        new Server(handle, Option.map handshake certificate)

#if !NETFRAMEWORK
    // The selection callback runs after ClientHello and can decline to supply a certificate.
    static member WithCertificateSelection(handle, select: bool -> X509Certificate2 option) =
        let handshake (tls: SslStream) first =
            let options = SslServerAuthenticationOptions(EnabledSslProtocols = SslProtocols.Tls12)
            options.ServerCertificateSelectionCallback <- fun _ _ -> Option.toObj (select first) :> X509Certificate
            tls.AuthenticateAsServer(options)
        new Server(handle, Some handshake)
#endif

    member _.Uri = Uri($"{scheme}://127.0.0.1:{port}/xroad")
    member _.Requests = requests.ToArray()

    interface IDisposable with
        member _.Dispose() =
            stopping <- true
            listener.Stop()
            worker.GetAwaiter().GetResult()

let reply contentType body (call: Uri -> 'T) =
    use server = new Server(fun _ stream -> respond stream contentType body)
    let result = call server.Uri
    result, (Array.exactlyOne server.Requests).Body

let clients = """<x:clientList xmlns:x="http://x-road.eu/xsd/xroad.xsd" xmlns:i="http://x-road.eu/xsd/identifiers">
    <x:member><x:id i:objectType="MEMBER"><i:memberClass>GOV</i:memberClass><i:memberCode>456</i:memberCode></x:id><x:name>Agency</x:name></x:member>
    <x:member><x:id i:objectType="SUBSYSTEM"><i:memberClass>GOV</i:memberClass><i:memberCode>456</i:memberCode><i:subsystemCode>registry</i:subsystemCode></x:id></x:member>
    <x:member><x:id i:objectType="SUBSYSTEM"><i:memberClass>GOV</i:memberClass><i:memberCode>456</i:memberCode><i:subsystemCode>other</i:subsystemCode></x:id></x:member>
    <x:member><x:id i:objectType="MEMBER"><i:memberClass>GOV</i:memberClass><i:memberCode>789</i:memberCode></x:id><x:name>Office</x:name></x:member>
</x:clientList>"""

let listMethodsResponse subsystem version =
    let field name value = if value = "" then "" else $"<i:{name}>{value}</i:{name}>"
    $"""<s:Envelope xmlns:s="http://schemas.xmlsoap.org/soap/envelope/"
        xmlns:x="http://x-road.eu/xsd/xroad.xsd" xmlns:i="http://x-road.eu/xsd/identifiers">
    <s:Body><x:listMethodsResponse><x:service>
        <i:xRoadInstance>EE</i:xRoadInstance><i:memberClass>GOV</i:memberClass>
        <i:memberCode>456</i:memberCode>{field "subsystemCode" subsystem}
        <i:serviceCode>lookup</i:serviceCode>{field "serviceVersion" version}
    </x:service></x:listMethodsResponse></s:Body>
</s:Envelope>"""

let multipartBody parts =
    [ for part in parts do
          yield "--parts"
          yield! part
      yield "--parts--"
      yield "" ]
    |> String.concat "\r\n"
    |> Encoding.UTF8.GetBytes

let serviceIdentifiers =
    let cases = Xunit.TheoryData<string, string, string, string>()
    cases.Add("SERVICE:EE/GOV/456/lookup", "", "lookup", "")
    cases.Add("SERVICE:EE/GOV/456/lookup/v1", "", "lookup", "v1")
    cases.Add("SERVICE:EE/GOV/456/lookup/v12", "", "lookup", "v12")
    cases.Add("SERVICE:EE/GOV/456/registry/lookup", "registry", "lookup", "")
    cases.Add("SERVICE:EE/GOV/456/registry/v1Beta", "registry", "v1Beta", "")
    cases.Add("SERVICE:EE/GOV/456/registry/lookup/v1", "registry", "lookup", "v1")
    cases.Add("SERVICE:EE/GOV/456/registry/v1/", "registry", "v1", "")
    cases.Add("SERVICE:EE/GOV/456//lookup/release", "", "lookup", "release")
    cases.Add("SERVICE:EE/GOV/456//lookup/v2.1", "", "lookup", "v2.1")
    cases

let checkWsdlTarget subsystem code version (envelope: XElement) =
    let checkField ns name expected (parent: XElement) =
        let child = parent.Element(XName.Get(name, ns))
        if expected = "" then Xunit.Assert.Null(child)
        else
            Xunit.Assert.NotNull(child)
            Xunit.Assert.Equal<string>(expected, child.Value)
    let service = envelope.Descendants(XName.Get("service", "http://x-road.eu/xsd/xroad.xsd")) |> Seq.exactlyOne
    let request = envelope.Descendants(XName.Get("getWsdl", "http://x-road.eu/xsd/xroad.xsd")) |> Seq.exactlyOne
    checkField "http://x-road.eu/xsd/identifiers" "subsystemCode" subsystem service
    checkField "http://x-road.eu/xsd/xroad.xsd" "serviceCode" code request
    checkField "http://x-road.eu/xsd/xroad.xsd" "serviceVersion" version request

// Keep the raw header and bytes available to both loopback servers and HTTP handlers.
let private wsdlEnvelope = """<s:Envelope xmlns:s="http://schemas.xmlsoap.org/soap/envelope/" xmlns:x="http://x-road.eu/xsd/xroad.xsd">
        <s:Body><x:getWsdlResponse><x:serviceCode>lookup</x:serviceCode><x:serviceVersion>v1</x:serviceVersion></x:getWsdlResponse></s:Body>
    </s:Envelope>"""

let wsdlRoot = [ "Content-Type: text/xml"; "Content-ID: <root>"; ""; wsdlEnvelope ]

let private wsdlParts root attachment =
    // The existing transport accepts an unquoted MIME type parameter.
    """multipart/related; type=text/xml; start="<root>"; boundary=parts""", multipartBody [root; attachment]

let private wsdlPart mediaType transferEncoding encoded =
    wsdlParts wsdlRoot [
        $"Content-Type: {mediaType}"; "Content-ID: <description>"
        $"Content-Transfer-Encoding: {transferEncoding}"; ""; encoded
    ]

let wsdlResponse (description: string) =
    wsdlPart "application/wsdl+xml" "base64" (Convert.ToBase64String(Encoding.UTF8.GetBytes(description)))

let missingWsdl = "multipart/related; boundary=parts", multipartBody [wsdlRoot]

let emptyContentIds = [ ""; "<>"; "(private-comment)"; "(note) < >" ]

let invalidStartParameter id =
    $"""multipart/related; start="{id}"; boundary=parts""",
    multipartBody [wsdlRoot; [ "Content-ID: <description>"; ""; "<private-body/>" ]]

let private description = """<definitions xmlns="http://schemas.xmlsoap.org/wsdl/" targetNamespace="urn:service">
    <types><xs:schema xmlns:xs="http://www.w3.org/2001/XMLSchema" targetNamespace="http://types.x-road.eu/">
        <xs:complexType name="Tõnu"/></xs:schema></types></definitions>"""

let private attachmentCases inputs =
    let cases = Xunit.TheoryData<string, string, byte[]>()
    for name, (contentType, body) in inputs do
        cases.Add(name, contentType, body)
    cases

let invalidContentTypesWithPrefixes =
    let headers = [
        "text/"
        "text/xml; charset=\"private-charset"
        "(private-comment)"
        "text/xml; private-token=a; private-token=b"
    ]
    List.allPairs headers [ ""; "\uFEFF" ]

let duplicatePartHeaders = [
    [ "Content-ID: <>"; "content-id: <report@example>" ]
    [ "Content-ID: <report@example>"; "Content-Type: text/"; "CONTENT-TYPE: text/xml" ]
    [ "Content-ID: <report@example>"; "Content-Transfer-Encoding:"; "\tprivate-encoding"; "content-transfer-encoding: binary" ]
    [ "Content-ID: <report@example>"; "Content-Type: text/xml"; "Content-Type: text/xml" ]
]

let invalidWsdlHeaders =
    attachmentCases [
        for header, prefix in invalidContentTypesWithPrefixes do
            header, wsdlPart header "binary" (prefix + description)
    ]

let encodedWsdlResponses =
    let latin1 (text: string) = Encoding.GetEncoding("iso-8859-1").GetBytes(text) |> Convert.ToBase64String
    let declared = """<?xml version="1.0" encoding="iso-8859-1"?>""" + description
    let quoted = description.Replace("=", "=3D").Replace("Tõnu", "T= \t\r\n=C3=b5nu")
    let utf16 = Array.append (Encoding.BigEndianUnicode.GetPreamble()) (Encoding.BigEndianUnicode.GetBytes(description))
    let root = [
        "Content-Type: text/xml; charset=iso-8859-1"; "Content-ID: <root>"; "Content-Transfer-Encoding: base64"; ""
        latin1 ("<!-- Tõnu -->" + wsdlEnvelope)
    ]
    let attachment = [ "Content-Type: text/xml"; "Content-ID: <description>"; ""; description ]
    let commentedRoot = [ "Content-Type: text/xml"; "Content-ID: (message) <root> (SOAP)"; ""; wsdlEnvelope ]
    let legacyRoot = [ "Content-Type: application/xop+xml; type=text/xml; charset=utf-8"; "Content-ID: <root>"; ""; wsdlEnvelope ]
    let cases = Xunit.TheoryData<string, string, byte[], string>()
    let add name (contentType, body) expected = cases.Add(name, contentType, body, expected)
    add "XML declaration" (wsdlPart "text/xml" "base64" (latin1 declared)) declared
    add "MIME overrides declaration" (wsdlPart "text/xml; charset=utf-8" "binary" declared) declared
    let bigEndian = declared.Replace("iso-8859-1", "utf-16be")
    let bytes = Encoding.BigEndianUnicode.GetBytes(bigEndian)
    add "UTF-16BE declaration" (wsdlPart "text/xml" "base64" (Convert.ToBase64String(bytes))) bigEndian
    for name, response in [
        "default", wsdlResponse description
        "Latin-1", wsdlPart "text/xml; charset=\"ISO-8859-1\"" "base64" (latin1 description)
        "folded headers", wsdlPart "text/xml;\r\n charset=iso-8859-1" "\r\n\tbase64" (latin1 description)
        "SOAP charset", wsdlParts root attachment
        "spaced charset", wsdlPart "text/xml; charset = iso-8859-1" "base64" (latin1 description)
        "comments in type", wsdlPart "text/xml; name=\"a (b)\"; charset (note) = \"iso-8859-1\"" "base64" (latin1 description)
        "comments in transfer encoding", wsdlPart "text/xml" "base64 (WSDL (document))" (Convert.ToBase64String(Encoding.UTF8.GetBytes(description)))
        "comments in ID", wsdlParts commentedRoot attachment
        "literal domain", ("""multipart/related; start="<root@[a;b]>"; boundary=parts""",
            multipartBody [attachment; [ "Content-ID: <root@[a;b]>"; ""; wsdlEnvelope ]])
        "comments in start", ("""multipart/related; type="text/xml"; start="<root> (SOAP)"; boundary=parts""", multipartBody [attachment; commentedRoot])
        "legacy multipart type and start", ("""multipart/related; type=text/xml; start="(SOAP) <root>"; boundary=parts""", multipartBody [attachment; wsdlRoot])
        "legacy root type", wsdlParts legacyRoot attachment
        "legacy part type", wsdlPart "application/xop+xml; type=text/xml; charset=iso-8859-1" "base64" (latin1 description)
        "relative location", wsdlParts wsdlRoot [ "Content-Location: service.wsdl"; ""; description ]
        "absolute location", wsdlParts wsdlRoot [ "Content-Location: https://example.org/service.wsdl"; ""; description ]
        "unreferenced", wsdlParts wsdlRoot [ "Content-Type: application/wsdl+xml"; ""; description ]
        "extension headers", wsdlParts wsdlRoot [ "X-Trace: first"; "X-Trace: second"; ""; description ]
        "quoted-printable", wsdlPart "application/wsdl+xml; charset=utf-8" "Quoted-Printable" quoted
        "UTF-8 BOM", wsdlPart "text/xml; charset=iso-8859-1" "binary" ("\uFEFF" + description)
        "UTF-16 BOM", wsdlPart "text/xml; charset=utf-16" "base64" (Convert.ToBase64String(utf16))
    ] do add name response description
    cases

let private invalidAsciiXml xml =
    let text = """<?xml version="1.0" encoding="us-ascii"?><!--Tõnu-->""" + xml
    Encoding.UTF8.GetBytes(text)

let invalidSoapEncoding =
    let root = [
        "Content-Type: text/xml"; "Content-ID: <root>"; "Content-Transfer-Encoding: base64"; ""
        Convert.ToBase64String(invalidAsciiXml wsdlEnvelope)
    ]
    wsdlParts root [ "Content-Type: text/xml"; "Content-ID: <description>"; ""; description ]

let invalidWsdlEncodings =
    let invalid (encoding: Encoding) bom bytes =
        Array.concat [ bom; encoding.GetBytes("<!--"); bytes; encoding.GetBytes("-->" + description) ]
        |> Convert.ToBase64String
    let utf8 = invalid Encoding.UTF8
    let utf16 = invalid Encoding.BigEndianUnicode (Encoding.BigEndianUnicode.GetPreamble())
    let invalidAscii = invalidAsciiXml (description.Replace("Tõnu", "Test"))
    let truncated = Array.append (Encoding.UTF8.GetBytes(description)) [| 0xc3uy |]
    attachmentCases [
        "unsupported charset", wsdlPart "text/xml; charset=private-charset" "binary" description
        "unsupported legacy charset", wsdlPart "application/xop+xml; type=text/xml; charset=private-charset" "binary" description
        "invalid UTF-8", wsdlPart "text/xml; charset=utf-8" "base64" (utf8 [||] [| 0xffuy |])
        "invalid UTF-8 with BOM", wsdlPart "text/xml" "base64" (utf8 (Encoding.UTF8.GetPreamble()) [| 0xffuy |])
        "unpaired surrogate", wsdlPart "text/xml; charset=utf-16" "base64" (utf16 [| 0xd8uy; 0uy |])
        "invalid declared ASCII", wsdlPart "text/xml" "base64" (Convert.ToBase64String(invalidAscii))
        "incomplete UTF-8", wsdlPart "text/xml; charset=utf-8" "base64" (Convert.ToBase64String(truncated))
    ]

let replyWithWsdl description call =
    let contentType, body = wsdlResponse description
    reply contentType body call

let wsdlHttpResponse description =
    let contentType, body = wsdlResponse description
    let content = new ByteArrayContent(body)
    content.Headers.TryAddWithoutValidation("Content-Type", contentType) |> ignore
    new HttpResponseMessage(Content = content)

let malformedWsdlResponses =
    let cases = Xunit.TheoryData<string, string, byte[]>()
    let envelope body =
        $"""<s:Envelope xmlns:s="http://schemas.xmlsoap.org/soap/envelope/">{body}</s:Envelope>"""
        |> Encoding.UTF8.GetBytes
    cases.Add("Soap body element was not found", "text/xml", envelope "")
    cases.Add("Soap message has empty payload", "text/xml", envelope "<s:Body/>")
    cases.Add("Unexpected end of multipart message", "multipart/related; boundary=parts",
              Encoding.UTF8.GetBytes("--parts\r\nContent-Type: text/xml\r\n\r\n<private-data/>"))
    cases.Add("Expected one multipart root", """multipart/related; start="<missing>"; boundary=parts""",
              multipartBody [[ "Content-ID: <root>"; ""; "<private-data/>" ]])
    cases.Add("Expected one multipart root", """multipart/related; start="<root@a> (SOAP)"; boundary=parts""",
              multipartBody [[ "Content-ID: <root@b> (SOAP)"; ""; wsdlEnvelope ]])
    cases.Add("Expected one multipart root", """multipart/related; start="<root@[a(b)]>"; boundary=parts""",
              multipartBody [[ "Content-ID: <root@[a(c)]>"; ""; wsdlEnvelope ]; [ "Content-ID: <wsdl>"; ""; description ]])
    cases.Add("Expected one multipart root", """multipart/related; start="<root> (SOAP)"; boundary=parts""",
              multipartBody [wsdlRoot; [ "Content-ID: <root> (other)"; ""; "<private-data/>" ]])
    for id in emptyContentIds do
        let contentType, body = wsdlParts wsdlRoot [ $"Content-ID: {id}"; ""; description ]
        cases.Add("Invalid content ID", contentType, body)
    for fields in duplicatePartHeaders do
        let contentType, body = wsdlParts wsdlRoot (fields @ [ ""; description ])
        cases.Add("Duplicate MIME header", contentType, body)
        let body = multipartBody [fields @ [ ""; wsdlEnvelope ]; [ "Content-ID: <description>"; ""; description ]]
        cases.Add("Duplicate MIME header", "multipart/related; boundary=parts", body)
    for header, prefix in invalidContentTypesWithPrefixes do
        let root = [ $"Content-Type: {header}"; "Content-ID: <root>"; ""; prefix + wsdlEnvelope ]
        let contentType, body = wsdlParts root [ "Content-ID: <description>"; ""; description ]
        cases.Add("Invalid content type", contentType, body)
    for transferEncoding in [ "base64 (unfinished"; "base (comment) 64"; "base64)" ] do
        let contentType, body = wsdlPart "text/xml" transferEncoding (Convert.ToBase64String(Encoding.UTF8.GetBytes(description)))
        cases.Add("Invalid content transfer encoding", contentType, body)
    for escape in [ "="; "=A"; "=Z0"; "=0Z"; "= \t"; "=A \r\n" ] do
        let contentType, body = wsdlPart "text/xml" "quoted-printable" ("<private-data/>" + escape)
        cases.Add("Invalid quoted-printable", contentType, body)
    cases

// A network deadline cannot stop a parser that loops on an already buffered response.
let checkMalformedResponse (check: unit -> unit) =
    let pending = Task.Run(Action check)
    if Task.WaitAny([| pending |], TimeSpan.FromSeconds(5.)) = -1 then
        raise (TimeoutException("The SOAP reader did not stop at the end of the response."))
    pending.GetAwaiter().GetResult()
