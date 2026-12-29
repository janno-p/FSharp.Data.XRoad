module FSharp.Data.XRoad.XRoadServerTests

open FSharp.Data.XRoad
open FsUnit.Xunit
open FsUnitTyped
open System
open System.Diagnostics
open System.IO
open System.Net.Http
open System.Reflection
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

#if !NETFRAMEWORK
// FSI needs the runtime at its original build location to find the adjacent typeproviders directory.
let private runDiscoveryScript (discovery: Uri) (runtime: Uri) =
    let configuration = typeof<XRoadServiceIdentifier>.Assembly.GetCustomAttribute<AssemblyConfigurationAttribute>().Configuration
    let library = Path.GetFullPath(Path.Combine(__SOURCE_DIRECTORY__, "../../src/FSharp.Data.XRoad/bin",
                                               configuration, "netstandard2.1", "FSharp.Data.XRoad.dll"))
    let folder = Directory.CreateTempSubdirectory("xroad-discovery-")
    try
        let source = File.ReadAllText(Path.Combine(__SOURCE_DIRECTORY__, "DiscoveredServices.fsx"))
        let script = Path.Combine(folder.FullName, "DiscoveredServices.fsx")
        File.WriteAllText(script, source.Replace("urn:discovery", discovery.AbsoluteUri))
        let start = ProcessStartInfo("dotnet", UseShellExecute = false, RedirectStandardError = true)
        start.ArgumentList.Add("fsi")
        for assembly in [ Path.Combine(AppContext.BaseDirectory, "NodaTime.dll")
                          Path.Combine(AppContext.BaseDirectory, "Optional.dll")
                          library ] do
            start.ArgumentList.Add("--reference:" + assembly)
        for arg in [ "--exec"; script; runtime.AbsoluteUri ] do start.ArgumentList.Add(arg)
        use fsi = Process.Start(start)
        let errors = fsi.StandardError.ReadToEndAsync()
        if not (fsi.WaitForExit(60000)) then
            fsi.Kill(entireProcessTree = true)
            fsi.WaitForExit()
            failwith "F# Interactive timed out during service discovery."
        Assert.True(fsi.ExitCode = 0, errors.GetAwaiter().GetResult())
    finally
        folder.Delete(true)

[<Fact>]
let ``Compiled discovered services send getWsdl only to the caller's runtime destinations`` () =
    use discovery = new SoapServer.Server(fun request stream ->
        let response =
            match request.Method, request.Path with
            | "GET", "/listClients?xRoadInstance=EE" -> SoapServer.clients
            | "POST", "/xroad" ->
                let xml = XElement.Parse(Text.Encoding.UTF8.GetString(request.Body))
                let producer = xml.Element(soap + "Header").Element(xroad + "service")
                Assert.Equal("listMethods", producer.Element(identifiers + "serviceCode").Value)
                match producer.Element(identifiers + "subsystemCode") with
                | null -> SoapServer.listMethodsResponse "" ""
                | subsystem -> SoapServer.listMethodsResponse subsystem.Value "v1"
            | _ -> failwith $"Unexpected {request.Method} {request.Path}"
        SoapServer.respond stream "text/xml" (Text.Encoding.UTF8.GetBytes(response)))
    let contentType, body = SoapServer.wsdlResponse "<definitions name='Tõnu'/>"
    use runtime = new SoapServer.Server(fun _ stream -> SoapServer.respond stream contentType body)
    runDiscoveryScript discovery.Uri runtime.Uri
    Assert.Equal(3, discovery.Requests.Length)
    let expected = [|
        "/xroad", "", ""
        "/xroad", "registry", "v1"
        "/other/xroad?tenant=test", "registry", "v1"
        "/other/xroad?tenant=test", "", ""
    |]
    Assert.Equal(expected.Length, runtime.Requests.Length)
    for (path, subsystem, version), request in Array.zip expected runtime.Requests do
        Assert.Equal("POST", request.Method)
        Assert.Equal(path, request.Path)
        Assert.Contains("X-Test-Client: runtime", request.Headers, StringComparer.OrdinalIgnoreCase)
        let xml = XElement.Parse(Text.Encoding.UTF8.GetString(request.Body))
        let header = xml.Element(soap + "Header")
        let client = header.Element(xroad + "client")
        Assert.Equal("123", client.Element(identifiers + "memberCode").Value)
        Assert.Equal("client", client.Element(identifiers + "subsystemCode").Value)
        Assert.Equal("456", header.Element(xroad + "service").Element(identifiers + "memberCode").Value)
        SoapServer.checkWsdlTarget subsystem "lookup" version xml
#endif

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

[<Fact>]
let ``Service identifiers preserve the producer, service code and version when round-tripped`` () =
    let optionalField = function null -> "" | value -> value
    for subsystem in [ null; ""; "registry"; "v1" ] do
        let producer = XRoadMemberIdentifier("EE", "GOV", "456", subsystem)
        for code in [ "Tõnu"; "v2"; "v000"; "V12"; "v1.1" ] do
            for version in [ null; ""; "v1"; "v123"; "alpha"; "v1.1" ] do
                let target = XRoadServiceIdentifier(producer, code, version)
                let parsed = XRoadServiceIdentifier.Parse(target.ToString())
                let expected = optionalField subsystem, code, optionalField version
                let actual = parsed.Owner.SubsystemCode, parsed.ServiceCode, parsed.ServiceVersion
                Assert.Equal(producer.ToString(), parsed.Owner.ToString())
                Assert.Equal(expected, actual)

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
let ``Cancelling GetWsdlAsync during a partial multipart response releases the connection`` () = task {
    use received = new ManualResetEventSlim()
    use disconnected = new ManualResetEventSlim()
    use server = new SoapServer.Server(fun _ stream ->
        SoapServer.write stream ("HTTP/1.1 200 OK\r\nContent-Type: multipart/related; boundary=parts\r\n" +
                                 "Content-Length: 1024\r\n\r\n--parts\r\nContent-Type: text/xml\r\n\r\n<")
        SoapServer.waitForDisconnect stream
        disconnected.Set())
    // Wait until the client has received the response headers before cancelling the buffered read.
    let handler =
        { new HttpClientHandler() with
            override _.SendAsync(request, token) =
                let sending = base.SendAsync(request, token)
                task {
                    let! response = sending
                    received.Set()
                    return response
                } }
    use http = new HttpClient(handler, BaseAddress = Uri(server.Uri, "/gateway/xroad?tenant=test"))
    use cancellation = new CancellationTokenSource()
    let pending = service.GetWsdlAsync(http, clientId, cancellation.Token)
    Assert.True(received.Wait(5000))
    Assert.False(pending.IsCompleted)
    cancellation.Cancel()
    let! completed = Task.WhenAny(pending, Task.Delay(4000))
    Assert.Same(pending, completed)
    let! _ = Assert.ThrowsAnyAsync<OperationCanceledException>(fun () -> pending)
    Assert.True(pending.IsCanceled)
    Assert.True(disconnected.Wait(4000))
    let request = Assert.Single(server.Requests)
    Assert.Equal("POST", request.Method)
    Assert.Equal("/gateway/xroad?tenant=test", request.Path)
    SoapServer.checkWsdlTarget "registry" "lookup" "v1" (XElement.Parse(Text.Encoding.UTF8.GetString(request.Body)))
}

[<Fact>]
let ``Concurrent GetWsdlAsync calls keep message IDs, destinations, attachments and cancellation independent`` () = task {
    let count = 64
    let address = Uri("https://server.example/default/xroad?tenant=test")
    let destination = Uri("https://other.example/override/xroad?tenant=test")
    let requests = Collections.Concurrent.ConcurrentQueue<string * string * Uri>()
    use started = new CountdownEvent(count)
    let release = TaskCompletionSource<unit>(TaskCreationOptions.RunContinuationsAsynchronously)
    let description memberCode = $"<definitions name='{memberCode}'/>"
    let handler =
        { new HttpMessageHandler() with
            override _.SendAsync(request, token) = task {
                let! xml = request.Content.ReadAsStringAsync()
                let header = XElement.Parse(xml).Element(soap + "Header")
                let memberCode = header.Element(xroad + "client").Element(identifiers + "memberCode").Value
                requests.Enqueue(header.Element(xroad + "id").Value, memberCode, request.RequestUri)
                if not started.IsSet then started.Signal() |> ignore
                do! release.Task
                token.ThrowIfCancellationRequested()
                return SoapServer.wsdlHttpResponse (description memberCode)
            } }
    use http = new HttpClient(handler, BaseAddress = address)
    use cancellation = new CancellationTokenSource()
    let invoke i =
        let client = XRoadMemberIdentifier("EE", "GOV", string i)
        let token = if i = 3 then cancellation.Token else CancellationToken.None
        if i % 2 = 0 then service.GetWsdlAsync(http, client, token)
        else service.GetWsdlAsync(http, client, destination, token)
    let calls = Array.init count invoke
    try
        Assert.True(started.Wait(5000))
        for call in calls do Assert.False(call.IsCompleted)
        cancellation.Cancel()
    finally
        release.SetResult(())
    for i, call in Array.indexed calls do
        if i = 3 then
            let! _ = Assert.ThrowsAnyAsync<OperationCanceledException>(fun () -> call)
            Assert.True(call.IsCanceled)
        else
            let! actual = call
            Assert.Equal(description (string i), actual)
    let! next = invoke count
    Assert.Equal(description (string count), next)
    Assert.Equal(count + 1, requests.Count)
    Assert.Distinct(requests |> Seq.map (fun (id, _, _) -> id))
    for i, (id, memberCode, uri) in requests |> Seq.sortBy (fun (_, code, _) -> int code) |> Seq.indexed do
        Assert.False(String.IsNullOrWhiteSpace(id))
        Assert.Equal(string i, memberCode)
        Assert.Equal((if i % 2 = 0 then address else destination), uri)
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
