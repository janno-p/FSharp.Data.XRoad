module FSharp.Data.XRoad.XRoadServerTests

open FSharp.Data.XRoad
open FsUnit.Xunit
open FsUnitTyped
open System
open System.Net.Http
open System.Threading
open System.Threading.Tasks
open System.Xml.Linq
open Xunit

type MemberServerType = LoadXRoadInstance<"urn:securityserver", "MEMBER:EE/BUSINESS/123456789">
type SubsystemServerType = LoadXRoadInstance<"urn:securityserver", "SUBSYSTEM:EE/BUSINESS/123456789/generic-consumer">

[<Fact>]
let ``Static parameters are converted into member properties`` () =
    MemberServerType.UriString |> shouldEqual "urn:securityserver"
    MemberServerType.IdentifierString |> shouldEqual "MEMBER:EE/BUSINESS/123456789"
    MemberServerType.XRoadInstance |> shouldEqual "EE"
    MemberServerType.MemberClass |> shouldEqual "BUSINESS"
    MemberServerType.MemberCode |> shouldEqual "123456789"
    // MemberServerType.SubsystemCode |> shouldEqual "generic-consumer" // should not exist
    MemberServerType.Identifier.ToString() |> shouldEqual "MEMBER:EE/BUSINESS/123456789"

[<Fact>]
let ``Static parameters are converted into subsystem properties`` () =
    SubsystemServerType.UriString |> shouldEqual "urn:securityserver"
    SubsystemServerType.IdentifierString |> shouldEqual "SUBSYSTEM:EE/BUSINESS/123456789/generic-consumer"
    SubsystemServerType.XRoadInstance |> shouldEqual "EE"
    SubsystemServerType.MemberClass |> shouldEqual "BUSINESS"
    SubsystemServerType.MemberCode |> shouldEqual "123456789"
    SubsystemServerType.SubsystemCode |> shouldEqual "generic-consumer"
    SubsystemServerType.Identifier.ToString() |> shouldEqual "SUBSYSTEM:EE/BUSINESS/123456789/generic-consumer"

let private clientId = XRoadMemberIdentifier("EE", "GOV", "123", "client")
let private registry = XRoadMemberIdentifier("EE", "GOV", "456", "registry")
let private service = XRoadServiceIdentifier(registry, "lookup", "v1")
let private wsdl = """<definitions xmlns="http://schemas.xmlsoap.org/wsdl/" targetNamespace="urn:registry"/>"""

let private download (uri: Uri) = MetaServices.Runtime.downloadWsdl uri.AbsoluteUri clientId service

[<Fact>]
let ``Runtime getWsdl returns the complete decoded attachment`` () =
    let actual, _ = SoapServer.replyWithWsdl wsdl download
    Assert.Equal(wsdl, actual)

let private checkDownloads contentType body (check: (unit -> string) -> unit) =
    use server = new SoapServer.Server(fun _ stream -> SoapServer.respond stream contentType body)
    use http = new HttpClient(BaseAddress = server.Uri)
    check (fun () -> service.GetWsdlAsync(http, clientId).GetAwaiter().GetResult())
    Assert.Single(server.Requests) |> ignore
    check (fun () -> download server.Uri)
    Assert.Equal(2, server.Requests.Length)

[<Fact>]
let ``Runtime getWsdl requires a service description attachment`` () =
    let contentType, body = SoapServer.missingWsdl
    checkDownloads contentType body (fun retrieve ->
        let error = Assert.Throws<InvalidOperationException>(fun () -> retrieve () |> ignore)
        Assert.Contains("Missing getWsdl attachment", error.Message))

[<Fact>]
let ``An explicit empty start parameter cannot select a SOAP root`` () =
    for id in SoapServer.emptyContentIds do
        let contentType, body = SoapServer.invalidStartParameter id
        checkDownloads contentType body (fun retrieve ->
            let error = Assert.Throws<InvalidOperationException>(fun () -> retrieve () |> ignore)
            Assert.Contains("Invalid content ID", error.Message))

let invalidWsdlHeaders = SoapServer.invalidWsdlHeaders

[<Theory>]
[<MemberData(nameof invalidWsdlHeaders)>]
let ``Runtime getWsdl rejects malformed attachment headers even with a BOM`` (_header: string, contentType: string, body: byte[]) =
    checkDownloads contentType body (fun retrieve ->
        let error = Assert.Throws<InvalidOperationException>(fun () -> retrieve () |> ignore)
        Assert.Equal("Invalid content type.", error.Message))

let encodedWsdlResponses = SoapServer.encodedWsdlResponses

[<Theory>]
[<MemberData(nameof encodedWsdlResponses)>]
let ``Runtime getWsdl decodes the attachment using its character encoding`` (_encoding: string, contentType: string, body: byte[], expected: string) =
    checkDownloads contentType body (fun retrieve -> Assert.Equal(expected, retrieve ()))

let invalidWsdlEncodings = SoapServer.invalidWsdlEncodings

[<Theory>]
[<MemberData(nameof invalidWsdlEncodings)>]
let ``Runtime getWsdl rejects invalid attachment encodings`` (_reason: string, contentType: string, body: byte[]) =
    checkDownloads contentType body (fun retrieve ->
        let error = Assert.Throws<InvalidOperationException>(fun () -> retrieve () |> ignore)
        Assert.Contains("character encoding", error.Message))

[<Fact>]
let ``Runtime getWsdl rejects invalid bytes in the SOAP envelope`` () =
    let contentType, body = SoapServer.invalidSoapEncoding
    checkDownloads contentType body (fun retrieve ->
        Assert.Throws<InvalidOperationException>(fun () -> retrieve () |> ignore) |> ignore)

let private soap = XNamespace.Get("http://schemas.xmlsoap.org/soap/envelope/")
let private xroad = XNamespace.Get("http://x-road.eu/xsd/xroad.xsd")
let private identifiers = XNamespace.Get("http://x-road.eu/xsd/identifiers")

let private fields (element: XElement) =
    element.Elements() |> Seq.map (fun e -> e.Name, e.Value) |> Seq.toList

type private RecordingHandler(?reply: CancellationToken -> Task<HttpResponseMessage>) =
    inherit HttpMessageHandler()
    let requests = ResizeArray<HttpRequestMessage * XElement>()
    let reply = defaultArg reply (fun _ -> Task.FromResult(SoapServer.wsdlHttpResponse wsdl))

    member _.Requests = requests

    override _.SendAsync(request, token) = task {
        Assert.Equal(HttpMethod.Post, request.Method)
        Assert.Equal("", Assert.Single(request.Headers.GetValues("SOAPAction")))
        Assert.Equal("text/xml; charset=utf-8", request.Content.Headers.ContentType.ToString())
        let! xml = request.Content.ReadAsStringAsync()
        requests.Add(request, XElement.Parse(xml))
        return! reply token
    }

let private checkBody version (envelope: XElement) =
    let payload = Assert.Single(envelope.Element(soap + "Body").Elements())
    Assert.Equal(xroad + "getWsdl", payload.Name)
    fields payload |> shouldEqual [
        xroad + "serviceCode", "lookup"
        match version with
        | Some v -> xroad + "serviceVersion", v
        | None -> ()
    ]

let serviceIdentifiers = SoapServer.serviceIdentifiers

[<Theory>]
[<MemberData(nameof serviceIdentifiers)>]
let ``Parsed service identifiers select the requested producer and version`` (value: string, subsystem: string, code: string, version: string) = task {
    let target = XRoadServiceIdentifier.Parse(value)
    Assert.Equal(value, target.ToString())
    let handler = new RecordingHandler()
    use http = new HttpClient(handler, BaseAddress = Uri("https://server.example/xroad"))
    let! _ = target.GetWsdlAsync(http, clientId)
    let _, envelope = Assert.Single(handler.Requests)
    SoapServer.checkWsdlTarget subsystem code version envelope
    let _, sent = SoapServer.replyWithWsdl wsdl (fun uri -> MetaServices.Runtime.downloadWsdl uri.AbsoluteUri clientId target)
    SoapServer.checkWsdlTarget subsystem code version (XElement.Parse(Text.Encoding.UTF8.GetString(sent)))
}

[<Fact>]
let ``GetWsdlAsync sends one meta service request to the complete base address and returns the decoded attachment`` () = task {
    let address = Uri("https://server.example/gateway/xroad?tenant=registry")
    let response = SoapServer.wsdlHttpResponse wsdl
    let handler = new RecordingHandler(fun _ -> Task.FromResult(response))
    use http = new HttpClient(handler, BaseAddress = address)
    let! actual = service.GetWsdlAsync(http, clientId)
    let request, envelope = Assert.Single(handler.Requests)
    for content in [ request.Content; response.Content ] do
        Assert.Throws<ObjectDisposedException>(fun () -> content.ReadAsByteArrayAsync() |> ignore) |> ignore
    Assert.Equal(wsdl, actual)
    Assert.Equal(address, request.RequestUri)
    Assert.Equal(soap + "Envelope", envelope.Name)
    let header = envelope.Element(soap + "Header")
    let identifier name kind expected =
        let element = header.Element(xroad + name)
        Assert.Equal<string>(kind, element.Attribute(identifiers + "objectType").Value)
        fields element |> shouldEqual expected
    identifier "client" "SUBSYSTEM" [
        identifiers + "xRoadInstance", "EE"; identifiers + "memberClass", "GOV"
        identifiers + "memberCode", "123"; identifiers + "subsystemCode", "client" ]
    identifier "service" "SERVICE" [
        identifiers + "xRoadInstance", "EE"; identifiers + "memberClass", "GOV"
        identifiers + "memberCode", "456"; identifiers + "subsystemCode", "registry"
        identifiers + "serviceCode", "getWsdl" ]
    Assert.Equal("4.0", header.Element(xroad + "protocolVersion").Value)
    Assert.False(String.IsNullOrWhiteSpace(header.Element(xroad + "id").Value))
    checkBody (Some "v1") envelope
}

[<Theory>]
[<InlineData("")>]
[<InlineData(null)>]
let ``An explicit destination overrides the base address for one call and an absent service version is omitted`` (version: string) = task {
    let address = Uri("https://server.example/default/xroad")
    let destination = Uri("https://other.example/override/xroad")
    let handler = new RecordingHandler()
    let timeout = TimeSpan.FromSeconds(15.)
    use http = new HttpClient(handler, BaseAddress = address, Timeout = timeout)
    http.DefaultRequestHeaders.Authorization <- Headers.AuthenticationHeaderValue("Bearer", "example")
    let headers = http.DefaultRequestHeaders.ToString()
    let unversioned = XRoadServiceIdentifier(registry, "lookup", version)
    let! first = unversioned.GetWsdlAsync(http, clientId, destination)
    let! second = unversioned.GetWsdlAsync(http, clientId)
    Assert.Equal(wsdl, first)
    Assert.Equal(wsdl, second)
    Assert.Equal<Uri>([ destination; address ], handler.Requests |> Seq.map (fun (r, _) -> r.RequestUri))
    for request, envelope in handler.Requests do
        Assert.Equal("Bearer example", request.Headers.Authorization.ToString())
        checkBody None envelope
    Assert.Equal(address, http.BaseAddress)
    Assert.Equal(timeout, http.Timeout)
    Assert.Equal(headers, http.DefaultRequestHeaders.ToString())
}

[<Fact>]
let ``Without a base address GetWsdlAsync requires a destination before sending`` () = task {
    let handler = new RecordingHandler()
    use http = new HttpClient(handler)
    let! error = Assert.ThrowsAsync<InvalidOperationException>(fun () -> service.GetWsdlAsync(http, clientId))
    Assert.Contains("destination", error.Message, StringComparison.OrdinalIgnoreCase)
    Assert.Contains("BaseAddress", error.Message)
    Assert.Empty(handler.Requests)
    let address = Uri("https://server.example/xroad")
    let! actual = service.GetWsdlAsync(http, clientId, address)
    Assert.Equal(wsdl, actual)
    let request, _ = Assert.Single(handler.Requests)
    Assert.Equal(address, request.RequestUri)
    Assert.Null(http.BaseAddress)
}

[<Fact>]
let ``An already cancelled GetWsdlAsync does not send a request`` () = task {
    let handler = new RecordingHandler()
    use http = new HttpClient(handler, BaseAddress = Uri("https://server.example/xroad"))
    let! _ = Assert.ThrowsAnyAsync<OperationCanceledException>(fun () ->
        service.GetWsdlAsync(http, clientId, CancellationToken(true)))
    Assert.Empty(handler.Requests)
}

[<Theory>]
[<InlineData(false)>]
[<InlineData(true)>]
let ``Cancellation stops an in-flight GetWsdlAsync without retrying or serializing the token`` (explicitDestination: bool) = task {
    let address = Uri("https://server.example/xroad")
    use cancellation = new CancellationTokenSource()
    use started = new ManualResetEventSlim()
    let mutable handlerToken = CancellationToken.None
    let handler = new RecordingHandler(fun token -> task {
        if not started.IsSet then
            handlerToken <- token
            started.Set()
            do! Task.Delay(5000, token)
        return SoapServer.wsdlHttpResponse wsdl
    })
    use http = new HttpClient(handler, BaseAddress = address)
    let pending =
        if explicitDestination then service.GetWsdlAsync(http, clientId, address, cancellation.Token)
        else service.GetWsdlAsync(http, clientId, cancellation.Token)
    Assert.True(started.Wait(5000))
    cancellation.Cancel()
    Assert.True(handlerToken.IsCancellationRequested)
    let! _ = Assert.ThrowsAnyAsync<OperationCanceledException>(fun () -> pending)
    Assert.True(pending.IsCanceled)
    let _, envelope = Assert.Single(handler.Requests)
    checkBody (Some "v1") envelope
    let! next = service.GetWsdlAsync(http, clientId, CancellationToken.None)
    Assert.Equal(wsdl, next)
    Assert.Equal(2, handler.Requests.Count)
}

[<Fact>]
let ``GetWsdlAsync observes cancellation between buffering and reading the attachment`` () = task {
    use cancellation = new CancellationTokenSource()
    let contentType, bytes = SoapServer.wsdlResponse wsdl
    let content =
        { new ByteArrayContent(bytes) with
            override _.Dispose(disposing) =
                base.Dispose(disposing)
                if disposing then cancellation.Cancel() }
    content.Headers.TryAddWithoutValidation("Content-Type", contentType) |> ignore
    let handler = new RecordingHandler(fun _ -> Task.FromResult(new HttpResponseMessage(Content = content)))
    use http = new HttpClient(handler, BaseAddress = Uri("https://server.example/xroad"))
    let! _ = Assert.ThrowsAnyAsync<OperationCanceledException>(fun () -> service.GetWsdlAsync(http, clientId, cancellation.Token))
    Assert.Single(handler.Requests) |> ignore
}

[<Fact>]
let ``GetWsdlAsync rejects multiple response content types`` () = task {
    let contentType, body = SoapServer.wsdlResponse wsdl
    let content = new ByteArrayContent(body)
    content.Headers.TryAddWithoutValidation("Content-Type", [| contentType; "text/plain" |]) |> ignore
    let handler = new RecordingHandler(fun _ -> Task.FromResult(new HttpResponseMessage(Content = content)))
    use http = new HttpClient(handler, BaseAddress = Uri("https://server.example/xroad"))
    let! error = Assert.ThrowsAsync<InvalidOperationException>(fun () -> service.GetWsdlAsync(http, clientId))
    Assert.Equal("Invalid content type.", error.Message)
    Assert.Single(handler.Requests) |> ignore
}

[<Fact>]
let ``After an HTTP failure only the caller retries GetWsdlAsync`` () = task {
    let failure = new HttpResponseMessage(Net.HttpStatusCode.ServiceUnavailable, Content = new StringContent("Unavailable"))
    let responses = [ failure; SoapServer.wsdlHttpResponse wsdl ] |> Collections.Generic.Queue
    let handler = new RecordingHandler(fun _ -> Task.FromResult(responses.Dequeue()))
    use http = new HttpClient(handler, BaseAddress = Uri("https://server.example/xroad"))
    let! _ = Assert.ThrowsAsync<HttpRequestException>(fun () -> service.GetWsdlAsync(http, clientId))
    Assert.Single(handler.Requests) |> ignore
    Assert.Throws<ObjectDisposedException>(fun () -> failure.Content.ReadAsByteArrayAsync() |> ignore) |> ignore
    let! retry = service.GetWsdlAsync(http, clientId)
    Assert.Equal(wsdl, retry)
    Assert.Equal(2, handler.Requests.Count)
}

let malformedWsdlResponses = SoapServer.malformedWsdlResponses

[<Theory>]
[<MemberData(nameof malformedWsdlResponses)>]
let ``Runtime getWsdl rejects malformed responses`` (reason: string, contentType: string, body: byte[]) =
    SoapServer.checkMalformedResponse (fun () ->
        checkDownloads contentType body (fun retrieve ->
            let error = Assert.ThrowsAny<Exception>(fun () -> retrieve () |> ignore)
            Assert.Contains(reason, error.Message)))
