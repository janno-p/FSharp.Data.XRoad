module internal FSharp.Data.XRoad.SoapServer

open System
open System.IO
open System.Net
open System.Net.Sockets
open System.Text
open System.Threading.Tasks

// Serve one buffered POST on an ephemeral loopback port, without an HTTP.sys reservation.
let reply contentType (body: byte[]) (call: Uri -> 'T) =
    let listener = new TcpListener(IPAddress.Loopback, 0)
    listener.Start()
    try
        let port = (listener.LocalEndpoint :?> IPEndPoint).Port
        let request = Task.Run(fun () ->
            use client = listener.AcceptTcpClient()
            client.ReceiveTimeout <- 5000
            use stream = client.GetStream()
            use reader = new BinaryReader(stream, Encoding.ASCII)
            let write (text: string) =
                let bytes = Encoding.ASCII.GetBytes(text)
                stream.Write(bytes, 0, bytes.Length)
            let readLine () =
                let line = StringBuilder()
                let mutable c = reader.ReadChar()
                while c <> '\n' do
                    line.Append(c) |> ignore
                    c <- reader.ReadChar()
                line.ToString().TrimEnd('\r')
            let headers = Seq.initInfinite (fun _ -> readLine()) |> Seq.takeWhile ((<>) "") |> Seq.toList
            if headers |> List.exists (fun h -> h.Equals("Expect: 100-continue", StringComparison.OrdinalIgnoreCase)) then
                write "HTTP/1.1 100 Continue\r\n\r\n"
            let length = headers |> List.find (fun h -> h.StartsWith("Content-Length:", StringComparison.OrdinalIgnoreCase))
            let requestBody = reader.ReadBytes(Int32.Parse(length.Substring("Content-Length:".Length)))
            write $"HTTP/1.1 200 OK\r\nContent-Type: {contentType}\r\nContent-Length: {body.Length}\r\nConnection: close\r\n\r\n"
            stream.Write(body, 0, body.Length)
            requestBody)
        let result = call (Uri($"http://127.0.0.1:{port}/xroad"))
        result, request.GetAwaiter().GetResult()
    finally
        listener.Stop()
