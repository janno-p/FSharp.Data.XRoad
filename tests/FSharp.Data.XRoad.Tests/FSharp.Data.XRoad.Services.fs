module FSharp.Data.XRoad.Services

open FSharp.Data.XRoad
open FsUnit.Xunit
open FsUnitTyped
open System
open System.IO
open System.Net.Http
open System.Text
open System.Xml.Linq
open Xunit

type ServiceTypes = GenerateTypesFromString<"""
<wsdl:definitions targetNamespace="http://test.x-road.eu/" xmlns:wsdl="http://schemas.xmlsoap.org/wsdl/" xmlns:soap="http://schemas.xmlsoap.org/wsdl/soap/" xmlns:id="http://x-road.eu/xsd/identifiers" xmlns:xrd="http://x-road.eu/xsd/xroad.xsd" xmlns:tns="http://test.x-road.eu/">
    <wsdl:types>
        <xs:schema elementFormDefault="unqualified" targetNamespace="http://test.x-road.eu/" xmlns:xs="http://www.w3.org/2001/XMLSchema">
            <xs:element name="helloService">
                <xs:complexType>
                    <xs:sequence>
                        <xs:element name="request">
                            <xs:complexType>
                                <xs:sequence>
                                    <xs:element name="name" type="xs:string">
                                        <xs:annotation>
                                            <xs:documentation>
                                                Name
                                            </xs:documentation>
                                        </xs:annotation>
                                    </xs:element>
                                </xs:sequence>
                            </xs:complexType>
                        </xs:element>
                    </xs:sequence>
                </xs:complexType>
            </xs:element>
            <xs:element name="helloServiceResponse">
                <xs:complexType>
                    <xs:sequence>
                        <xs:element name="request">
                            <xs:complexType>
                                <xs:sequence>
                                    <xs:element name="name" nillable="true" type="xs:string"/>
                                </xs:sequence>
                            </xs:complexType>
                        </xs:element>
                        <xs:element name="response">
                            <xs:complexType>
                                <xs:sequence>
                                    <xs:element name="message" type="xs:string">
                                        <xs:annotation>
                                            <xs:documentation>
                                                Service response
                                            </xs:documentation>
                                        </xs:annotation>
                                    </xs:element>
                                </xs:sequence>
                            </xs:complexType>
                        </xs:element>
                    </xs:sequence>
                </xs:complexType>
            </xs:element>
            <xs:element name="helloService2" type="xs:string" />
            <xs:element name="helloServiceResponse2" type="xs:string" />
            <xs:element name="wrapped">
                <xs:complexType>
                    <xs:sequence>
                        <xs:element name="value" type="xs:string" />
                        <xs:sequence>
                            <xs:element name="count" type="xs:int" />
                            <xs:element name="value" type="xs:string" />
                            <xs:sequence minOccurs="0">
                                <xs:element name="note" type="xs:string" />
                                <xs:choice>
                                    <xs:element name="yes" type="xs:string" />
                                    <xs:element name="no" type="xs:string" />
                                </xs:choice>
                            </xs:sequence>
                        </xs:sequence>
                    </xs:sequence>
                </xs:complexType>
            </xs:element>
        </xs:schema>
    </wsdl:types>
    <wsdl:message name="requestheader">
        <wsdl:part name="client" element="xrd:client" />
        <wsdl:part name="service" element="xrd:service" />
        <wsdl:part name="userId" element="xrd:userId" />
        <wsdl:part name="id" element="xrd:id" />
        <wsdl:part name="issue" element="xrd:issue"/>
        <wsdl:part name="protocolVersion" element="xrd:protocolVersion" />
    </wsdl:message>
    <wsdl:message name="helloService">
        <wsdl:part name="body" element="tns:helloService"/>
    </wsdl:message>
    <wsdl:message name="helloServiceResponse">
        <wsdl:part name="body" element="tns:helloServiceResponse"/>
    </wsdl:message>
    <wsdl:message name="helloService2">
        <wsdl:part name="body" element="tns:helloService2"/>
    </wsdl:message>
    <wsdl:message name="helloServiceResponse2">
        <wsdl:part name="body" element="tns:helloServiceResponse2"/>
    </wsdl:message>
    <wsdl:message name="wrapped">
        <wsdl:part name="body" element="tns:wrapped"/>
    </wsdl:message>
    <wsdl:portType name="testServicePortType">
        <wsdl:operation name="helloService">
            <wsdl:input message="tns:helloService"/>
            <wsdl:output message="tns:helloServiceResponse"/>
        </wsdl:operation>
        <wsdl:operation name="helloService2">
            <wsdl:input message="tns:helloService2"/>
            <wsdl:output message="tns:helloServiceResponse2"/>
        </wsdl:operation>
        <wsdl:operation name="wrapped">
            <wsdl:input message="tns:wrapped"/>
            <wsdl:output message="tns:helloServiceResponse2"/>
        </wsdl:operation>
    </wsdl:portType>
    <wsdl:binding name="testServiceBinding" type="tns:testServicePortType">
        <soap:binding style="document" transport="http://schemas.xmlsoap.org/soap/http" />
        <wsdl:operation name="wrapped">
            <soap:operation soapAction="" style="document" />
            <xrd:version>v2</xrd:version>
            <wsdl:input><soap:body parts="body" use="literal"/></wsdl:input>
            <wsdl:output><soap:body parts="body" use="literal"/></wsdl:output>
        </wsdl:operation>
        <wsdl:operation name="helloService">
            <wsdl:documentation>
                <xrd:title xml:lang="et">Isikute nimekirja küsimine nime järgi</xrd:title>
            </wsdl:documentation>
            <soap:operation soapAction="" style="document" />
            <id:version>v1</id:version>
            <wsdl:input>
                <soap:body parts="body" use="literal"/>
                <soap:header message="tns:requestheader" part="client" use="literal"/>
                <soap:header message="tns:requestheader" part="service" use="literal"/>
                <soap:header message="tns:requestheader" part="userId" use="literal"/>
                <soap:header message="tns:requestheader" part="id" use="literal"/>
                <soap:header message="tns:requestheader" part="issue" use="literal"/>
                <soap:header message="tns:requestheader" part="protocolVersion" use="literal"/>
            </wsdl:input>
            <wsdl:output>
                <soap:body parts="body" use="literal"/>
                <soap:header message="tns:requestheader" part="client" use="literal"/>
                <soap:header message="tns:requestheader" part="service" use="literal"/>
                <soap:header message="tns:requestheader" part="userId" use="literal"/>
                <soap:header message="tns:requestheader" part="id" use="literal"/>
                <soap:header message="tns:requestheader" part="issue" use="literal"/>
                <soap:header message="tns:requestheader" part="protocolVersion" use="literal"/>
            </wsdl:output>
        </wsdl:operation>
    </wsdl:binding>
    <wsdl:binding name="withoutDefaultBinding" type="tns:testServicePortType">
        <soap:binding style="document" transport="http://schemas.xmlsoap.org/soap/http" />
        <wsdl:operation name="helloService2">
            <soap:operation soapAction="" style="document" />
            <id:version>v1</id:version>
            <wsdl:input>
                <soap:body parts="body" use="literal"/>
            </wsdl:input>
            <wsdl:output>
                <soap:body parts="body" use="literal"/>
            </wsdl:output>
        </wsdl:operation>
    </wsdl:binding>
    <wsdl:service name="testService">
        <wsdl:port binding="tns:testServiceBinding" name="testServicePort">
            <soap:address location="http://localhost:8080/Test/Endpoint" />
        </wsdl:port>
    </wsdl:service>
    <wsdl:service name="withoutDefault">
        <wsdl:port binding="tns:withoutDefaultBinding" name="withoutDefaultPort" />
    </wsdl:service>
</wsdl:definitions>""", LanguageCode="et">

[<Fact>]
let ``No default constructor for port type when soap address is not set`` () =
    let portTy = typeof<ServiceTypes.withoutDefault.withoutDefaultPort>
    portTy.GetConstructor([||]) |> should be Null
    portTy.GetConstructor([| typeof<string> |]) |> should not' (be Null)
    portTy.GetConstructor([| typeof<Uri> |]) |> should not' (be Null)

[<Fact>]
let ``Generates default constructor for port type`` () =
    let service = ServiceTypes.testService.testServicePort()
    service.Uri |> shouldEqual (Uri("http://localhost:8080/Test/Endpoint"))

[<Fact>]
let ``Generates uri string constructor for port type`` () =
    let service = ServiceTypes.testService.testServicePort("urn:test")
    service.Uri |> shouldEqual (Uri("urn:test"))

[<Fact>]
let ``Generates uri uri constructor for port type`` () =
    let uri = Uri("urn:test")
    let service = ServiceTypes.testService.testServicePort(uri)
    service.Uri |> shouldEqual uri

[<Fact>]
let ``Nested sequences in a request wrapper generate ordered operation parameters`` () =
    let port = typeof<ServiceTypes.testService.testServicePort>
    let operation = port.GetMethod("wrapped")
    operation |> should not' (be Null)
    let parameters = operation.GetParameters()
    parameters |> Array.map _.Name |> shouldEqual [| "header"; "value"; "count"; "value2"; "note"; "choiceArg1" |]
    parameters[4].ParameterType |> shouldEqual typeof<Optional.Option<string>>
    let serializeRequest = serialize port "http://test.x-road.eu/" (SerializerContext()) "wrapped"
    let noChoice = Optional.Option.None<ServiceTypes.testService.testServicePort.wrappedChoiceArg1Type>()
    let xml = serializeRequest [| "first"; 2; "last"; Optional.Option.None<string>(); noChoice |]
    Assert.Contains("<tns:wrapped><value>first</value><count>2</count><value>last</value></tns:wrapped>", xml)
    let choice = ServiceTypes.testService.testServicePort.wrappedChoiceArg1Type.New_yes("ok")
    let withChoice = serializeRequest [| "first"; 2; "last"; Optional.Option.Some<string>("text"); Optional.Option.Some<_>(choice) |]
    Assert.Contains("<value>last</value><note>text</note><yes>ok</yes></tns:wrapped>", withChoice)

[<Fact>]
let ``Generated operation serializes its request in the SOAP body`` () =
    let service = ServiceTypes.testService.testServicePort()
    let req = ServiceTypes.DefinedTypes.EuXRoadTest.helloService_requestType(name="Mauno")
    use message = new MemoryStream()
    service.RequestReady.Add(fun args ->
        args.Request.Save(message)
        // Stop before the generated operation sends the request.
        raise (OperationCanceledException()))

    Assert.Throws<OperationCanceledException>(fun () -> service.helloService(XRoadHeader(), req) |> ignore)
    |> ignore

    // Save includes the HTTP headers before the SOAP envelope.
    let raw = Encoding.UTF8.GetString(message.ToArray())
    let envelope = XElement.Parse(raw.Substring(raw.IndexOf('<')))
    let body = envelope.Element(XName.Get("Body", XmlNamespace.SoapEnv))
    let operation = body.Element(XName.Get("helloService", "http://test.x-road.eu/"))
    operation.Elements(XName.Get("request")).Elements(XName.Get("name"))
    |> Seq.map _.Value
    |> Seq.toList
    |> shouldEqual ["Mauno"]

let private save (write: Stream -> unit) =
    use copy = new MemoryStream()
    write copy
    Assert.True(copy.CanWrite)
    copy.ToArray()

[<Fact>]
let ``Can save a generated SOAP request twice and cancel before transmission`` () =
    let service = ServiceTypes.testService.testServicePort()
    let header =
        XRoadHeader(
            Client = XRoadMemberIdentifier("EE", "GOV", "123", "client"),
            Producer = XRoadMemberIdentifier("EE", "GOV", "456", "registry"),
            ProtocolVersion = "4.0")
    let mutable messageId = ""
    let mutable message = [||]
    service.RequestReady.Add(fun args ->
        Assert.Same(header, args.Header)
        args.ServiceCode |> shouldEqual "wrapped"
        args.ServiceVersion |> shouldEqual "v2"
        Assert.False(String.IsNullOrWhiteSpace(args.RequestId))
        messageId <- args.RequestId
        message <- save args.Request.Save
        save args.Request.Save |> shouldEqual message
        raise (OperationCanceledException()))

    Assert.Throws<OperationCanceledException>(fun () ->
        service.wrapped(header, "first", 2, "last", Optional.Option.None<_>(), Optional.Option.None<_>()) |> ignore)
    |> ignore

    let raw = Encoding.UTF8.GetString(message)
    let separator = raw.IndexOf("\r\n\r\n", StringComparison.Ordinal)
    let headers = raw.Substring(0, separator)
    Assert.Contains("Content-Type: text/xml; charset=utf-8", headers)
    Assert.Contains("SOAPAction:", headers)
    let soap = XNamespace.Get("http://schemas.xmlsoap.org/soap/envelope/")
    let xrd = XNamespace.Get("http://x-road.eu/xsd/xroad.xsd")
    let identifier = XNamespace.Get("http://x-road.eu/xsd/identifiers")
    let envelope = XElement.Parse(raw.Substring(separator + 4))
    envelope.Name |> shouldEqual (soap + "Envelope")
    let soapHeader = envelope.Element(soap + "Header")
    soapHeader.Element(xrd + "id").Value |> shouldEqual messageId
    soapHeader.Element(xrd + "protocolVersion").Value |> shouldEqual "4.0"
    soapHeader.Element(xrd + "client").Element(identifier + "subsystemCode").Value |> shouldEqual "client"
    let target = soapHeader.Element(xrd + "service")
    target.Element(identifier + "subsystemCode").Value |> shouldEqual "registry"
    target.Element(identifier + "serviceCode").Value |> shouldEqual "wrapped"
    target.Element(identifier + "serviceVersion").Value |> shouldEqual "v2"
    let operation = envelope.Element(soap + "Body").Elements() |> Seq.exactlyOne
    operation.Name |> shouldEqual (XName.Get("wrapped", "http://test.x-road.eu/"))
    operation.Elements()
    |> Seq.map (fun x -> x.Name, x.Value)
    |> Seq.toList
    |> shouldEqual [XName.Get("value"), "first"; XName.Get("count"), "2"; XName.Get("value"), "last"]

[<Fact>]
let ``Saving both messages preserves the same SOAP exchange across HTTP transports`` () = task {
    let response = """<soap:Envelope xmlns:soap="http://schemas.xmlsoap.org/soap/envelope/">
        <soap:Body><t:helloServiceResponse xmlns:t="http://test.x-road.eu/">
            <request><name>Mauno</name></request>
            <response><message>Tere, Mauno!</message></response>
        </t:helloServiceResponse></soap:Body>
    </soap:Envelope>"""
    let mutable savedRequest = ""
    let mutable savedResponse = ""
    let header = XRoadHeader(Id = "call-1")
    let req = ServiceTypes.DefinedTypes.EuXRoadTest.helloService_requestType(name="Mauno")
    let call (uri: Uri) =
        let service = ServiceTypes.testService.testServicePort(uri)
        service.RequestReady.Add(fun args ->
            savedRequest <- Encoding.UTF8.GetString(save args.Request.Save))
        service.ResponseReady.Add(fun args ->
            args.RequestId |> shouldEqual "call-1"
            let first = save args.Response.Save
            save args.Response.Save |> shouldEqual first
            savedResponse <- Encoding.UTF8.GetString(first))
        service.helloService(header, req)

    let result, sent = SoapServer.reply "text/xml; charset=utf-8" (Encoding.UTF8.GetBytes(response)) call
    result.response.message |> shouldEqual "Tere, Mauno!"
    Assert.Contains("<name>Mauno</name>", savedRequest)
    Assert.EndsWith("\r\n\r\n" + Encoding.UTF8.GetString(sent), savedRequest)
    Assert.Contains("Content-Type: text/xml; charset=utf-8", savedResponse)
    Assert.EndsWith("\r\n\r\n" + response, savedResponse)

    let handler =
        { new HttpMessageHandler() with
            override _.SendAsync(request, _) = task {
                let! body = request.Content.ReadAsByteArrayAsync()
                body |> shouldEqual sent
                request.Content.Headers.ContentType.ToString() |> shouldEqual "text/xml; charset=utf-8"
                return new HttpResponseMessage(Content = new StringContent(response, Encoding.UTF8, "text/xml"))
            } }
    use client = new HttpClient(handler)
    let port = typeof<ServiceTypes.testService.testServicePort>
    let! otherResult, _ = callWithHttpClient client port "helloService" header [| req |]
    Assert.Equivalent(result, otherResult)
}
