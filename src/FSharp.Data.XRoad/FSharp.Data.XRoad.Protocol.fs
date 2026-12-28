namespace FSharp.Data.XRoad.Protocol

open FSharp.Data.XRoad
open FSharp.Data.XRoad.Emit
open FSharp.Data.XRoad.Extensions
open System
open System.IO
open System.Net
open System.Net.Http
open System.Net.Security
open System.Reflection
open System.Threading
open System.Xml
open System.Xml.XPath

[<AutoOpen>]
module internal Helpers =
    let [<Literal>] FAULT_PATH = "/*[local-name()='Envelope' and namespace-uri()='http://schemas.xmlsoap.org/soap/envelope/']/*[local-name()='Body' and namespace-uri()='http://schemas.xmlsoap.org/soap/envelope/']/*[faultCode|faultString]"

type internal XRoadFault(faultCode: string, faultString) =
    inherit Exception(faultString)
    member val FaultCode = faultCode with get
    member val FaultString = faultString with get

module internal SoapMessage =
    let private checkXRoadFault envelope =
        use content = new StringReader(envelope)
        use reader = XmlReader.Create(content)
        let doc = XPathDocument(reader)
        let nav = doc.CreateNavigator()
        match nav.SelectSingleNode(FAULT_PATH) with
        | null -> ()
        | node ->
            let faultCode = node.SelectSingleNode("./faultCode")
            let faultString = node.SelectSingleNode("./faultString")
            let nodeToString = Option.ofObj >> Option.map (fun x -> (x: XPathNavigator).InnerXml) >> Option.defaultValue ""
            raise (XRoadFault(faultCode |> nodeToString, faultString |> nodeToString))

    let deserializeEnvelope (methodMap: MethodMap) defaultOffset root (attachments: BinaryContent list) =
        let envelope = MimeXml.readText root
        checkXRoadFault envelope
        use content = new StringReader(envelope)
        use reader = XmlReader.Create(content)
        if not (reader.MoveToElement(0, "Envelope", XmlNamespace.SoapEnv)) then
            failwith "Soap envelope element was not found in response message."
        if not (reader.MoveToElement(1, "Body", XmlNamespace.SoapEnv)) then
            failwith "Soap body element was not found in response message."
        let context = SerializerContext(DefaultOffset=defaultOffset)
        for part in attachments do
            context.AddAttachment(part.ContentID, part, false)
        if not (reader.MoveToElement(2, null, null)) then
            failwith "Soap message has empty payload in response."
        // TODO : validate response wrapper element
        match reader.LocalName, reader.NamespaceURI with
        | "Fault", XmlNamespace.SoapEnv -> failwith $"Request resulted an error: %s{reader.ReadInnerXml()}"
        | _ -> methodMap.Deserializer.Invoke(reader, context)

    let deserialize methodMap defaultOffset contentType body =
        let root, attachments = MultipartMessage.read contentType body
        deserializeEnvelope methodMap defaultOffset root attachments, attachments

    type Request = {
        XRoadHeader: XRoadHeader
        MessageId: string
        ServiceCode: string
        ServiceVersion: string
        ContentType: string
        Headers: (string * string) list
        Body: byte[]
    }

    let private serializeMultipart (context: SerializerContext) (envelope: MemoryStream) =
        use stream = new MemoryStream()
        use writer = new StreamWriter(stream, NewLine = "\r\n")
        let boundaryMarker = getUUID()
        let rootId = $"<XML-{boundaryMarker}>"
        let contentType, rootType =
            if context.IsMtomMessage then
                $@"multipart/related; type=""application/xop+xml""; start=""{rootId}""; start-info=""text/xml""; boundary=""{boundaryMarker}""",
                @"application/xop+xml; charset=UTF-8; type=""text/xml"""
            else
                $@"multipart/related; type=""text/xml""; start=""{rootId}""; boundary=""{boundaryMarker}""",
                "text/xml; charset=UTF-8"
        writer.WriteLine()
        writer.WriteLine("--{0}", boundaryMarker)
        writer.WriteLine("Content-Type: {0}", rootType)
        writer.WriteLine("Content-Transfer-Encoding: 8bit")
        writer.WriteLine("Content-ID: {0}", rootId)
        writer.WriteLine()
        writer.Flush()
        envelope.WriteTo(stream)
        for KeyValue(contentId, part) in context.Attachments do
            writer.WriteLine()
            writer.WriteLine("--{0}", boundaryMarker)
            writer.WriteLine("Content-Disposition: attachment; filename=notAnswering")
            writer.WriteLine("Content-Type: application/octet-stream")
            writer.WriteLine("Content-Transfer-Encoding: binary")
            writer.WriteLine("Content-ID: <{0}>", contentId)
            writer.WriteLine()
            writer.Flush()
            use contentStream = part.OpenStream()
            contentStream.CopyTo(stream)
        writer.WriteLine()
        writer.WriteLine("--{0}--", boundaryMarker)
        writer.Flush()
        contentType, stream.ToArray()

    let private writeStringHeader (methodMap: MethodMap) req ns (writer: XmlWriter) value name =
        if req |> Array.exists ((=) name) || value |> String.IsNullOrEmpty |> not then
            writer.WriteStartElement(name, ns)
            if methodMap.Request.IsEncoded then
                writer.WriteStartAttribute("type", XmlNamespace.Xsi)
                writer.WriteQualifiedName("string", XmlNamespace.Xsd)
                writer.WriteEndAttribute()
            if String.IsNullOrEmpty(value) |> not then
                writer.WriteValue(value)
            writer.WriteEndElement()

    let private writeClientHeader (value: XRoadMemberIdentifier) req (writer: XmlWriter) =
        if req |> Array.exists ((=) "client") || not (value |> isNull) then
            writer.WriteStartElement("client", XmlNamespace.XRoad)
            if not (value |> isNull) then
                writer.WriteStartAttribute("objectType", XmlNamespace.XRoadIdentifiers)
                writer.WriteValue(value.ObjectId)
                writer.WriteEndAttribute()
                writer.WriteStartElement("xRoadInstance", XmlNamespace.XRoadIdentifiers)
                if not <| String.IsNullOrEmpty(value.XRoadInstance) then
                    writer.WriteValue(value.XRoadInstance)
                writer.WriteEndElement()
                writer.WriteStartElement("memberClass", XmlNamespace.XRoadIdentifiers)
                if not <| String.IsNullOrEmpty(value.MemberClass) then
                    writer.WriteValue(value.MemberClass)
                writer.WriteEndElement()
                writer.WriteStartElement("memberCode", XmlNamespace.XRoadIdentifiers)
                if not <| String.IsNullOrEmpty(value.MemberCode) then
                    writer.WriteValue(value.MemberCode)
                writer.WriteEndElement()
                if String.IsNullOrWhiteSpace(value.SubsystemCode) |> not then
                    writer.WriteStartElement("subsystemCode", XmlNamespace.XRoadIdentifiers)
                    writer.WriteValue(value.SubsystemCode)
                    writer.WriteEndElement()
            writer.WriteEndElement()

    let private writeServiceHeader (methodMap: MethodMap) (value: XRoadMemberIdentifier) req (writer: XmlWriter) =
        if req |> Array.exists ((=) "service") || not (value |> isNull) then
            writer.WriteStartElement("service", XmlNamespace.XRoad)
            if not (value |> isNull) then
                writer.WriteStartAttribute("objectType", XmlNamespace.XRoadIdentifiers)
                writer.WriteValue(SERVICE_OBJECT_ID)
                writer.WriteEndAttribute()
                writer.WriteStartElement("xRoadInstance", XmlNamespace.XRoadIdentifiers)
                if not <| String.IsNullOrEmpty(value.XRoadInstance) then
                    writer.WriteValue(value.XRoadInstance)
                writer.WriteEndElement()
                writer.WriteStartElement("memberClass", XmlNamespace.XRoadIdentifiers)
                if not <| String.IsNullOrEmpty(value.MemberClass) then
                    writer.WriteValue(value.MemberClass)
                writer.WriteEndElement()
                writer.WriteStartElement("memberCode", XmlNamespace.XRoadIdentifiers)
                if not <| String.IsNullOrEmpty(value.MemberCode) then
                    writer.WriteValue(value.MemberCode)
                writer.WriteEndElement()
                if String.IsNullOrWhiteSpace(value.SubsystemCode) |> not then
                    writer.WriteStartElement("subsystemCode", XmlNamespace.XRoadIdentifiers)
                    writer.WriteValue(value.SubsystemCode)
                    writer.WriteEndElement()
                writer.WriteStartElement("serviceCode", XmlNamespace.XRoadIdentifiers)
                if not <| String.IsNullOrEmpty(methodMap.ServiceCode) then
                    writer.WriteValue(methodMap.ServiceCode)
                writer.WriteEndElement()
                match methodMap.ServiceVersion with
                | Some(version) ->
                    writer.WriteStartElement("serviceVersion", XmlNamespace.XRoadIdentifiers)
                    writer.WriteValue(version)
                    writer.WriteEndElement()
                | None -> ()
            writer.WriteEndElement()

    let private writeXRoadHeader (methodMap: MethodMap) (id: string) (header: XRoadHeader) (writer: XmlWriter) =
        methodMap.RequiredHeaders.Keys |> Seq.iteri (fun i ns ->
            if writer.LookupPrefix(ns) |> isNull then
                writer.WriteAttributeString("xmlns", $"ns{i + 1}", XmlNamespace.Xmlns, ns))
        let requiredHeaders = match methodMap.RequiredHeaders.TryGetValue(XmlNamespace.XRoad) with true, xs -> xs | _ -> [||]
        let writeStringHeader' = writeStringHeader methodMap requiredHeaders XmlNamespace.XRoad writer
        if writer.LookupPrefix(XmlNamespace.XRoadIdentifiers) |> isNull then
            writer.WriteAttributeString("xmlns", "id", XmlNamespace.Xmlns, XmlNamespace.XRoadIdentifiers)
        writer |> writeClientHeader header.Client requiredHeaders
        writer |> writeServiceHeader methodMap header.Producer requiredHeaders
        writeStringHeader' id "id"
        writeStringHeader' header.UserId "userId"
        writeStringHeader' header.Issue "issue"
        writeStringHeader' header.ProtocolVersion "protocolVersion"
        header.Unresolved |> Seq.iter _.WriteTo(writer)

    let serialize (methodMap: MethodMap) defaultOffset (header: XRoadHeader) args =
        let messageId = if String.IsNullOrWhiteSpace(header.Id) then getUUID() else header.Id
        use content = new MemoryStream()
        use sw = new StreamWriter(content)
        let context = SerializerContext(DefaultOffset=defaultOffset, IsMultipart = methodMap.Request.IsMultipart)
        use writer = XmlWriter.Create(sw)
        writer.WriteStartDocument()
        writer.WriteStartElement("soapenv", "Envelope", XmlNamespace.SoapEnv)
        writer.WriteAttributeString("xmlns", "xsi", XmlNamespace.Xmlns, XmlNamespace.Xsi)
        writer.WriteAttributeString("xmlns", "xro", XmlNamespace.Xmlns, XmlNamespace.XRoad)
        methodMap.Namespaces |> Seq.iteri (fun i ns -> writer.WriteAttributeString("xmlns", $"ns%d{i}", XmlNamespace.Xmlns, ns))
        methodMap.Request.Accessor |> Option.iter (fun acc -> writer.WriteAttributeString("xmlns", "acc", XmlNamespace.Xmlns, acc.Namespace))
        if methodMap.Request.IsEncoded then
            writer.WriteAttributeString("xmlns", "xsd", XmlNamespace.Xmlns, XmlNamespace.Xsd)
            writer.WriteAttributeString("encodingStyle", XmlNamespace.SoapEnv, XmlNamespace.SoapEnc)
        writer.WriteStartElement("Header", XmlNamespace.SoapEnv)
        writer |> writeXRoadHeader methodMap messageId header
        writer.WriteEndElement()
        writer.WriteStartElement("Body", XmlNamespace.SoapEnv)
        methodMap.Serializer.Invoke(writer, args, context)
        writer.WriteEndElement()
        writer.WriteEndDocument()
        writer.Flush()
        let multipart = context.Attachments.Count > 0
        let contentType, body =
            if multipart then serializeMultipart context content
            else "text/xml; charset=utf-8", content.ToArray()
        { XRoadHeader = header
          MessageId = messageId
          ServiceCode = methodMap.ServiceCode
          ServiceVersion = methodMap.ServiceVersion |> Option.defaultValue ""
          ContentType = contentType
          Headers = [ "SOAPAction", ""; if multipart then "MIME-Version", "1.0" ]
          Body = body }

module internal HttpClientTransport =
    let contentType (content: HttpContent) =
        // Legacy multipart responses can have unquoted MIME parameters.
        match content.Headers.TryGetValues("Content-Type") with
        | true, values ->
            match Seq.tryExactlyOne values with
            | Some value -> value
            | None -> invalidOp "Invalid content type."
        | _ -> ""

    let send (client: HttpClient) (destination: Uri) (message: SoapMessage.Request) (cancellationToken: CancellationToken) = task {
        if isNull client then nullArg "httpClient"
        let destination = if isNull destination then client.BaseAddress else destination
        if isNull destination then
            invalidOp "Supply a destination URI or set HttpClient.BaseAddress."
        use request = new HttpRequestMessage(HttpMethod.Post, destination)
        request.Content <- new ByteArrayContent(message.Body)
        request.Content.Headers.ContentType <- Headers.MediaTypeHeaderValue.Parse(message.ContentType)
        for name, value in message.Headers do
            request.Headers.Add(name, value)
        use! response = client.SendAsync(request, cancellationToken).ConfigureAwait(false)
        cancellationToken.ThrowIfCancellationRequested()
        response.EnsureSuccessStatusCode() |> ignore
        let! body = response.Content.ReadAsByteArrayAsync().ConfigureAwait(false)
        return contentType response.Content, body
    }

module internal WebRequestTransport =
    let private save (headers: WebHeaderCollection) (body: byte[]) (output: Stream) =
        let bytes = headers.ToByteArray()
        output.Write(bytes, 0, bytes.Length)
        output.Write(body, 0, body.Length)

    let send (endpoint: AbstractEndpointDeclaration) (message: SoapMessage.Request) =
        let request = WebRequest.Create(endpoint.Uri, Method="POST", ContentType=message.ContentType) |> unbox<HttpWebRequest>
        for name, value in message.Headers do
            request.Headers.Set(name, value)
        if endpoint.AcceptedServerCertificate |> isNull |> not then
            request.ServerCertificateValidationCallback <-
                (fun _ cert _ errors -> if errors = SslPolicyErrors.None then true else cert = endpoint.AcceptedServerCertificate)
        endpoint.AuthenticationCertificates |> Seq.iter (request.ClientCertificates.Add >> ignore)

        let outgoing =
            { new IXRoadRequest with
                member _.HttpWebRequest = request
                member _.Save(output) = save request.Headers message.Body output }
        endpoint.TriggerRequestReady(RequestReadyEventArgs(outgoing, message.XRoadHeader, message.MessageId, message.ServiceCode, message.ServiceVersion))
        do
            use stream = request.GetRequestStream()
            stream.Write(message.Body, 0, message.Body.Length)

        use response = request.GetResponse()
        use stream = response.GetResponseStream()
        let body = readBytes stream
        let headers = response.Headers
        let incoming =
            { new IXRoadResponse with
                member _.Save(output) = save headers body output }
        endpoint.TriggerResponseReady(ResponseReadyEventArgs(incoming, message.XRoadHeader, message.MessageId, message.ServiceCode, message.ServiceVersion))
        response.ContentType, body

type public XRoadUtil =
    static member MakeServiceCall(endpoint: AbstractEndpointDeclaration, methodName: string, header: XRoadHeader, args: obj[]) =
        let serviceMethod = endpoint.GetType().GetMethod(methodName, BindingFlags.Instance ||| BindingFlags.DeclaredOnly ||| BindingFlags.NonPublic ||| BindingFlags.Public)
        let serviceMethodMap = getMethodMap serviceMethod
        let message = SoapMessage.serialize serviceMethodMap endpoint.DefaultOffset header args
        let contentType, body = WebRequestTransport.send endpoint message
        let result, attachments = SoapMessage.deserialize serviceMethodMap endpoint.DefaultOffset contentType body
        if serviceMethod.ReturnType.IsGenericType && serviceMethod.ReturnType.GetGenericTypeDefinition() = typedefof<MultipartResponse<_>> then
            Activator.CreateInstance(serviceMethod.ReturnType, [| box result; box attachments |])
        else result
