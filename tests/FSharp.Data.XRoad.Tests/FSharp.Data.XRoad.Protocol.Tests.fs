module FSharp.Data.XRoad.Protocol.Tests

open FSharp.Data.XRoad
open FSharp.Data.XRoad.Protocol
open FsUnitTyped
open System
open System.IO
open System.Net
open System.Net.Sockets
open System.Text
open Xunit

type private TestEndpoint(uri) =
    inherit AbstractEndpointDeclaration(uri)

let private methodMap =
    { Deserializer = DeserializerDelegate(fun _ _ -> box ())
      Serializer = OperationSerializerDelegate(fun _ _ _ -> ())
      Request = { IsEncoded = false; IsMultipart = false; Accessor = None }
      Response = { IsEncoded = false; IsMultipart = false; Accessor = None }
      ServiceCode = "testSvc"
      ServiceVersion = None
      Namespaces = []
      RequiredHeaders = dict [] }

let rec private startListener attempts =
    let probe = new TcpListener(IPAddress.Loopback, 0)
    probe.Start()
    let port = (probe.LocalEndpoint :?> IPEndPoint).Port
    probe.Stop()
    let listener = new HttpListener()
    let uri = Uri($"http://127.0.0.1:{port}/")
    listener.Prefixes.Add(uri.AbsoluteUri)
    try
        listener.Start()
        listener, uri
    with :? HttpListenerException ->
        listener.Close()
        if attempts > 1 then startListener (attempts - 1) else reraise()

let private retrieveMessage statusCode contentType (responseBody: string) =
    let listener, uri = startListener 5
    use server = listener
    let sendResponse = task {
        let! ctx = server.GetContextAsync()
        use response = ctx.Response
        ctx.Request.InputStream.CopyTo(Stream.Null)
        let bytes = Encoding.UTF8.GetBytes(responseBody)
        response.StatusCode <- statusCode
        response.ContentType <- contentType
        response.ContentLength64 <- int64 bytes.Length
        response.OutputStream.Write(bytes, 0, bytes.Length)
    }

    let ep = TestEndpoint(uri)
    let mutable responseReadyFired = false
    ep.ResponseReady.Add(fun _ -> responseReadyFired <- true)
    use req = new XRoadRequest(ep, methodMap, XRoadHeader(ProtocolVersion = "4.0"))
    req.CreateMessage([||])
    req.SendMessage()
    let ex = Record.Exception(fun () ->
        use resp = new XRoadResponse(ep, req, methodMap)
        resp.RetrieveMessage() |> ignore)
    sendResponse.GetAwaiter().GetResult()
    ex, responseReadyFired

[<Theory>]
[<InlineData(200)>]
[<InlineData(500)>]
let ``SOAP fault with standard faultcode and faultstring is raised as XRoadFault`` (statusCode: int) =
    let body = "<soap:Fault><faultcode>soap:Server</faultcode><faultstring>test fault</faultstring></soap:Fault>"
    let xml = $"""<soap:Envelope xmlns:soap="http://schemas.xmlsoap.org/soap/envelope/"><soap:Body>{body}</soap:Body></soap:Envelope>"""
    let ex, responseReadyFired = retrieveMessage statusCode "text/xml; charset=utf-8" xml
    let fault = Assert.IsType<XRoadFault>(ex)
    fault.FaultCode |> shouldEqual "soap:Server"
    fault.FaultString |> shouldEqual "test fault"
    responseReadyFired |> shouldEqual true

[<Theory>]
[<InlineData("text/html", "<html><body>Internal error")>]
[<InlineData("text/xml", "not an xml")>]
[<InlineData("text/xml", "<error>Internal error</error>")>]
let ``HTTP error without SOAP fault is raised as WebException`` (contentType: string, responseBody: string) =
    let ex, _ = retrieveMessage 500 contentType responseBody
    let error = Assert.IsType<WebException>(ex)
    use response = error.Response :?> HttpWebResponse
    response.StatusCode |> shouldEqual HttpStatusCode.InternalServerError
