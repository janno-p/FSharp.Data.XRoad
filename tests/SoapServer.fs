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
type Server(handle: Request -> Stream -> unit, ?certificate: X509Certificate2) =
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
    let scheme = if certificate.IsSome then "https" else "http"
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
                match certificate with
                | None -> serve stream
                | Some cert ->
                    use tls = new SslStream(stream)
                    // A client rejecting the certificate can disconnect before sending HTTP.
                    try
                        tls.AuthenticateAsServer(cert, false, SslProtocols.Tls12, false)
                        serve tls
                    with
                    | :? AuthenticationException | :? IOException -> ()
        with
        | :? SocketException | :? ObjectDisposedException | :? InvalidOperationException when stopping -> ()

    let worker = Task.Factory.StartNew(Action run, TaskCreationOptions.LongRunning)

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

let multipartBody parts =
    [ for part in parts do
          yield "--parts"
          yield! part
      yield "--parts--"
      yield "" ]
    |> String.concat "\r\n"
    |> Encoding.UTF8.GetBytes

// Keep the raw header and bytes available to both loopback servers and HTTP handlers.
let wsdlResponse (description: string) =
    let envelope = """<s:Envelope xmlns:s="http://schemas.xmlsoap.org/soap/envelope/" xmlns:x="http://x-road.eu/xsd/xroad.xsd">
        <s:Body><x:getWsdlResponse><x:serviceCode>lookup</x:serviceCode><x:serviceVersion>v1</x:serviceVersion></x:getWsdlResponse></s:Body>
    </s:Envelope>"""
    let body = multipartBody [
        [ "Content-Type: text/xml"; "Content-ID: <root>"; ""; envelope ]
        [ "Content-Type: application/wsdl+xml"; "Content-ID: <description>"
          "Content-Transfer-Encoding: base64"; ""; Convert.ToBase64String(Encoding.UTF8.GetBytes(description)) ]
    ]
    // The existing transport accepts an unquoted MIME type parameter.
    """multipart/related; type=text/xml; start="<root>"; boundary=parts""", body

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
    cases

// A network deadline cannot stop a parser that loops on an already buffered response.
let checkMalformedResponse (check: unit -> unit) =
    let pending = Task.Run(Action check)
    if Task.WaitAny([| pending |], TimeSpan.FromSeconds(5.)) = -1 then
        raise (TimeoutException("The SOAP reader did not stop at the end of the response."))
    pending.GetAwaiter().GetResult()
