module FSharp.Data.XRoad.Serialization.Attributes

open FSharp.Data.XRoad
open FSharp.Data.XRoad.Attributes
open FsUnit.Xunit
open FsUnitTyped
open System
open Xunit

type AttributeTypes = GenerateTypesFromString<"""
<wsdl:definitions targetNamespace="http://test.x-road.eu/" xmlns:wsdl="http://schemas.xmlsoap.org/wsdl/" xmlns:tns="http://test.x-road.eu/">
    <wsdl:types>
        <xs:schema targetNamespace="http://test.x-road.eu/" xmlns:xs="http://www.w3.org/2001/XMLSchema">
            <xs:complexType name="WithAttributes">
                <xs:sequence>
                    <xs:element name="Value" type="xs:string" />
                </xs:sequence>
                <xs:attribute name="id" type="xs:int" use="required" />
                <xs:attribute name="code" type="xs:string" use="required" />
                <xs:attribute name="count" type="xs:int" />
                <xs:attribute name="note" type="xs:string" use="optional" />
            </xs:complexType>
            <xs:complexType name="WithAttributeTypes">
                <xs:sequence />
                <xs:attribute name="flag" type="xs:boolean" />
                <xs:attribute name="total" type="xs:integer" />
                <xs:attribute name="ratio" type="xs:float" />
                <xs:attribute name="date" type="xs:date" />
                <xs:attribute name="hash" type="xs:hexBinary" />
                <xs:attribute name="data" type="xs:base64Binary" />
                <xs:attribute name="color">
                    <xs:simpleType>
                        <xs:restriction base="xs:string">
                            <xs:enumeration value="red" />
                            <xs:enumeration value="green" />
                        </xs:restriction>
                    </xs:simpleType>
                </xs:attribute>
                <xs:attribute name="with-dash" type="xs:string" />
                <xs:attribute name="qualified" type="xs:string" form="qualified" />
                <xs:attribute ref="xml:lang" />
            </xs:complexType>
            <xs:complexType name="DerivedWithAttributes">
                <xs:complexContent>
                    <xs:extension base="tns:WithAttributes">
                        <xs:sequence>
                            <xs:element name="Other" type="xs:string" />
                        </xs:sequence>
                        <xs:attribute name="extra" type="xs:string" />
                    </xs:extension>
                </xs:complexContent>
            </xs:complexType>
            <xs:complexType name="ShoeSize">
                <xs:simpleContent>
                    <xs:extension base="xs:integer">
                        <xs:attribute name="country" type="xs:string" />
                    </xs:extension>
                </xs:simpleContent>
            </xs:complexType>
        </xs:schema>
    </wsdl:types>
</wsdl:definitions>""">

let [<Literal>] PRODUCER_NAMESPACE = "http://test.x-road.eu/"

[<Interface>]
type IServices =
    [<XRoadOperation("Service1", "v1", ProtocolVersion = "4.0")>]
    [<XRoadRequest("Service1", PRODUCER_NAMESPACE)>]
    [<XRoadResponse("Service1Response", PRODUCER_NAMESPACE)>]
    abstract Service1: [<XRoadElement>] request: AttributeTypes.DefinedTypes.EuXRoadTest.WithAttributes -> AttributeTypes.DefinedTypes.EuXRoadTest.WithAttributes

    [<XRoadOperation("Service2", "v1", ProtocolVersion = "4.0")>]
    [<XRoadRequest("Service2", PRODUCER_NAMESPACE)>]
    [<XRoadResponse("Service2Response", PRODUCER_NAMESPACE)>]
    abstract Service2: [<XRoadElement>] request: AttributeTypes.DefinedTypes.EuXRoadTest.WithAttributeTypes -> AttributeTypes.DefinedTypes.EuXRoadTest.WithAttributeTypes

    [<XRoadOperation("Service3", "v1", ProtocolVersion = "4.0")>]
    [<XRoadRequest("Service3", PRODUCER_NAMESPACE)>]
    [<XRoadResponse("Service3Response", PRODUCER_NAMESPACE)>]
    abstract Service3: [<XRoadElement>] request: AttributeTypes.DefinedTypes.EuXRoadTest.ShoeSize -> AttributeTypes.DefinedTypes.EuXRoadTest.ShoeSize

let internal serialize = serialize typeof<IServices> PRODUCER_NAMESPACE
let internal serialize' = serialize (SerializerContext())

let internal deserialize = deserialize typeof<IServices>
let deserialize' = deserialize (SerializerContext())

let private body content =
    $"""<?xml version="1.0" encoding="utf-8"?><Body xmlns:xsi="http://www.w3.org/2001/XMLSchema-instance" xmlns:tns="http://test.x-road.eu/" xmlns:test="testns">%s{content}</Body>"""

/// Deserializes given element and returns the same value serialized as request.
let private roundtrip serviceName content =
    let value = body $"<tns:%s{serviceName}%s{content}</tns:%s{serviceName}>" |> deserialize' serviceName
    serialize' serviceName [| value |]

let private request serviceName content =
    body $"<tns:%s{serviceName}><request%s{content}</request></tns:%s{serviceName}>"

[<Fact>]
let ``required attributes are not optional properties`` () =
    let typ = typeof<AttributeTypes.DefinedTypes.EuXRoadTest.WithAttributes>
    typ.GetProperty("id").PropertyType |> shouldEqual typeof<int>
    typ.GetProperty("code").PropertyType |> shouldEqual typeof<string>

[<Fact>]
let ``attributes are optional by default`` () =
    let typ = typeof<AttributeTypes.DefinedTypes.EuXRoadTest.WithAttributes>
    typ.GetProperty("count").PropertyType |> shouldEqual typeof<Optional.Option<int>>
    typ.GetProperty("note").PropertyType |> shouldEqual typeof<Optional.Option<string>>

[<Fact>]
let ``can serialize and deserialize attributes`` () =
    let content = " id=\"1\" code=\"a &amp; b\" count=\"0\" note=\"\"><Value>test</Value>"
    roundtrip "Service1" content |> shouldEqual (request "Service1" content)

[<Fact>]
let ``optional attributes without value are not serialized`` () =
    let content = " id=\"1\" code=\"x\"><Value>test</Value>"
    roundtrip "Service1" content |> shouldEqual (request "Service1" content)

[<Theory>]
[<InlineData("flag=\"true\"")>]
[<InlineData("total=\"12345678901234567890\"")>]
[<InlineData("ratio=\"1.5\"")>]
[<InlineData("date=\"2020-02-29+02:00\"")>]
[<InlineData("hash=\"00FFA5\"")>]
[<InlineData("data=\"AP+l\"")>]
[<InlineData("color=\"green\"")>]
[<InlineData("with-dash=\"x\"")>]
[<InlineData("tns:qualified=\"x\"")>]
[<InlineData("xml:lang=\"et\"")>]
let ``can use attribute type`` (attribute: string) =
    let expected = body $"<tns:Service2><request %s{attribute} /></tns:Service2>"
    roundtrip "Service2" $" %s{attribute}>" |> shouldEqual expected

[<Fact>]
let ``binary attributes are not sent as attachments`` () =
    let value = body "<tns:Service2 data=\"AP+l\" hash=\"00FFA5\" />" |> deserialize' "Service2"
    let context = SerializerContext(IsMultipart = true)
    serialize context "Service2" [| value |]
    |> shouldEqual (body "<tns:Service2><request hash=\"00FFA5\" data=\"AP+l\" /></tns:Service2>")
    context.Attachments.Count |> shouldEqual 0

[<Fact>]
let ``can use attributes of simpleContent type`` () =
    let content = " country=\"EE\">42"
    roundtrip "Service3" content |> shouldEqual (request "Service3" content)

[<Fact>]
let ``can use inherited attributes of derived type`` () =
    let content = " xsi:type=\"tns:DerivedWithAttributes\" id=\"1\" code=\"x\" extra=\"y\"><Value>a</Value><Other>b</Other>"
    roundtrip "Service1" content |> shouldEqual (request "Service1" content)

[<Fact>]
let ``cannot serialize required attribute without value`` () =
    let value = AttributeTypes.DefinedTypes.EuXRoadTest.WithAttributes(Value = "test")
    (fun () -> serialize' "Service1" [| box value |] |> ignore)
    |> should (throwWithMessage "Not nullable property `code` of type `http://test.x-road.eu/:WithAttributes` has null value.") typeof<Exception>

[<Fact>]
let ``cannot deserialize when required attribute is missing`` () =
    let xml = body "<tns:Service1 id=\"1\"><Value>test</Value></tns:Service1>"
    (fun () -> deserialize' "Service1" xml |> ignore)
    |> should (throwWithMessage "Attribute `code` was expected in type `http://test.x-road.eu/:WithAttributes`, but it was not found.") typeof<Exception>
