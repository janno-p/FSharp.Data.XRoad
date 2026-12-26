namespace FSharp.Data.XRoad

open FSharp.Data.XRoad.Attributes
open FSharp.Data.XRoad.Emit
open FsUnit.Xunit
open FsUnitTyped
open System
open System.IO
open System.Net.Http
open System.Reflection
open System.Text
open System.Xml

[<AutoOpen>]
module internal Helpers =
    let assertPropertyType (typ: Type) name (expected: Type) =
        let property = typ.GetProperty(name)
        Xunit.Assert.True(not (isNull property), $"Missing property {typ.FullName}.{name}")
        property.PropertyType |> shouldEqual expected

    let assertTypeAttribute name ns isAnonymous layout (typ: Type) =
        let attr = typ.GetCustomAttribute<XRoadTypeAttribute>()
        attr |> should not' (be Null)
        attr.IsAnonymous |> shouldEqual isAnonymous
        attr.Layout |> shouldEqual layout
        attr.Name |> shouldEqual name
        attr.Namespace |> shouldEqual ns

    let serialize (serviceType: Type) producerNamespace context nm value =
        let map = serviceType.GetMethod(nm) |> getMethodMap
        use stream = new MemoryStream()
        use sw = new StreamWriter(stream, Encoding.UTF8)
        use writer = XmlWriter.Create(sw)
        writer.WriteStartDocument()
        writer.WriteStartElement("Body")
        writer.WriteAttributeString("xmlns", "xsi", XmlNamespace.Xmlns, XmlNamespace.Xsi)
        writer.WriteAttributeString("xmlns", "tns", XmlNamespace.Xmlns, producerNamespace)
        writer.WriteAttributeString("xmlns", "test", XmlNamespace.Xmlns, "testns")
        map.Serializer.Invoke(writer, value, context)
        writer.WriteEndElement()
        writer.WriteEndDocument()
        writer.Flush()
        stream.Position <- 0L
        use reader = new StreamReader(stream, Encoding.UTF8)
        reader.ReadToEnd()

    let deserialize (serviceType: Type) context (nm: string) (xml: string) =
        let map = serviceType.GetMethod(nm) |> getMethodMap
        use textReader = new StringReader(xml)
        use reader = XmlReader.Create(textReader)
        while reader.Read() && not (reader.NodeType = XmlNodeType.Element && reader.Depth = 1) do ()
        map.Deserializer.Invoke(reader, context)

    let serializeRequest (serviceType: Type) methodName header args =
        let map = serviceType.GetMethod(methodName) |> getMethodMap
        let message = Protocol.SoapMessage.serialize map NodaTime.Offset.Zero header args
        let request = new HttpRequestMessage(HttpMethod.Post, "http://localhost/")
        request.Content <- new ByteArrayContent(message.Body)
        request.Content.Headers.ContentType <- Headers.MediaTypeHeaderValue.Parse(message.ContentType)
        for name, value in message.Headers do
            request.Headers.Add(name, value)
        request

    let deserializeResponse (serviceType: Type) methodName (content: HttpContent) = task {
        let map = serviceType.GetMethod(methodName) |> getMethodMap
        let! body = content.ReadAsByteArrayAsync()
        return Protocol.SoapMessage.deserialize map NodaTime.Offset.Zero (content.Headers.ContentType.ToString()) body
    }

    let callWithHttpClient (client: HttpClient) serviceType methodName header args = task {
        use request = serializeRequest serviceType methodName header args
        use! response = client.SendAsync(request)
        return! deserializeResponse serviceType methodName response.Content
    }
