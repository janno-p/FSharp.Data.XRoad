module FSharp.Data.XRoad.Serialization.BinaryContent

open FSharp.Data.XRoad
open FSharp.Data.XRoad.Attributes
open FsUnit.Xunit
open FsUnitTyped
open Xunit

type BinaryTypes = GenerateTypesFromString<"""
<wsdl:definitions targetNamespace="http://test.x-road.eu/" xmlns:wsdl="http://schemas.xmlsoap.org/wsdl/" xmlns:tns="http://test.x-road.eu/">
    <wsdl:types>
        <xs:schema targetNamespace="http://test.x-road.eu/" xmlns:xs="http://www.w3.org/2001/XMLSchema" xmlns:xmime="http://www.w3.org/2005/05/xmlmime">
            <xs:complexType name="HasHexBinary">
                <xs:sequence>
                    <xs:element name="Content" type="xs:hexBinary" nillable="true" />
                </xs:sequence>
            </xs:complexType>
            <xs:complexType name="HasBase64Binary">
                <xs:sequence>
                    <xs:element name="Content" type="xs:base64Binary" nillable="true" />
                </xs:sequence>
            </xs:complexType>
            <xs:complexType name="HasHexBinaryArray">
                <xs:sequence>
                    <xs:element name="Content" type="xs:hexBinary" maxOccurs="unbounded" />
                    <xs:element name="Last" type="xs:string" />
                </xs:sequence>
            </xs:complexType>
            <xs:complexType name="HasXopHexBinary">
                <xs:sequence>
                    <xs:element name="Content" type="xs:hexBinary" xmime:expectedContentTypes="application/octet-stream" />
                </xs:sequence>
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
    abstract Service1: [<XRoadElement>] request: BinaryTypes.DefinedTypes.EuXRoadTest.HasHexBinary -> BinaryTypes.DefinedTypes.EuXRoadTest.HasHexBinary

    [<XRoadOperation("Service2", "v1", ProtocolVersion = "4.0")>]
    [<XRoadRequest("Service2", PRODUCER_NAMESPACE)>]
    [<XRoadResponse("Service2Response", PRODUCER_NAMESPACE)>]
    abstract Service2: [<XRoadElement>] request: BinaryTypes.DefinedTypes.EuXRoadTest.HasBase64Binary -> BinaryTypes.DefinedTypes.EuXRoadTest.HasBase64Binary

    [<XRoadOperation("Service3", "v1", ProtocolVersion = "4.0")>]
    [<XRoadRequest("Service3", PRODUCER_NAMESPACE)>]
    [<XRoadResponse("Service3Response", PRODUCER_NAMESPACE)>]
    abstract Service3: [<XRoadElement>] request: BinaryTypes.DefinedTypes.EuXRoadTest.HasHexBinaryArray -> BinaryTypes.DefinedTypes.EuXRoadTest.HasHexBinaryArray

    [<XRoadOperation("Service4", "v1", ProtocolVersion = "4.0")>]
    [<XRoadRequest("Service4", PRODUCER_NAMESPACE)>]
    [<XRoadResponse("Service4Response", PRODUCER_NAMESPACE)>]
    abstract Service4: [<XRoadElement>] request: BinaryTypes.DefinedTypes.EuXRoadTest.HasXopHexBinary -> BinaryTypes.DefinedTypes.EuXRoadTest.HasXopHexBinary

let internal serialize = serialize typeof<IServices> PRODUCER_NAMESPACE
let internal serialize' = serialize (SerializerContext())

let internal deserialize = deserialize typeof<IServices>
let deserialize' = deserialize (SerializerContext())

let private content = [| 0uy; 255uy; 165uy |]

[<Fact>]
let ``can serialize null hexBinary content`` () =
    serialize' "Service1" [| BinaryTypes.DefinedTypes.EuXRoadTest.HasHexBinary() |> box |]
    |> shouldEqual """<?xml version="1.0" encoding="utf-8"?><Body xmlns:xsi="http://www.w3.org/2001/XMLSchema-instance" xmlns:tns="http://test.x-road.eu/" xmlns:test="testns"><tns:Service1><request><Content xsi:nil="true" /></request></tns:Service1></Body>"""

[<Fact>]
let ``can serialize hexBinary content`` () =
    serialize' "Service1" [| BinaryTypes.DefinedTypes.EuXRoadTest.HasHexBinary(Content = BinaryContent.Create(content)) |> box |]
    |> shouldEqual """<?xml version="1.0" encoding="utf-8"?><Body xmlns:xsi="http://www.w3.org/2001/XMLSchema-instance" xmlns:tns="http://test.x-road.eu/" xmlns:test="testns"><tns:Service1><request><Content>00FFA5</Content></request></tns:Service1></Body>"""

[<Fact>]
let ``can serialize base64Binary content`` () =
    serialize' "Service2" [| BinaryTypes.DefinedTypes.EuXRoadTest.HasBase64Binary(Content = BinaryContent.Create(content)) |> box |]
    |> shouldEqual """<?xml version="1.0" encoding="utf-8"?><Body xmlns:xsi="http://www.w3.org/2001/XMLSchema-instance" xmlns:tns="http://test.x-road.eu/" xmlns:test="testns"><tns:Service2><request><Content>AP+l</Content></request></tns:Service2></Body>"""

[<Fact>]
let ``can serialize hexBinary content as attachment`` () =
    let context = SerializerContext(IsMultipart = true)
    serialize context "Service1" [| BinaryTypes.DefinedTypes.EuXRoadTest.HasHexBinary(Content = BinaryContent.Create("test-id", content)) |> box |]
    |> shouldEqual """<?xml version="1.0" encoding="utf-8"?><Body xmlns:xsi="http://www.w3.org/2001/XMLSchema-instance" xmlns:tns="http://test.x-road.eu/" xmlns:test="testns"><tns:Service1><request><Content href="cid:test-id" /></request></tns:Service1></Body>"""
    context.Attachments.ContainsKey("test-id") |> shouldEqual true

[<Fact>]
let ``can serialize hexBinary content as XOP attachment`` () =
    let context = SerializerContext()
    let xml = serialize context "Service4" [| BinaryTypes.DefinedTypes.EuXRoadTest.HasXopHexBinary(Content = BinaryContent.Create("test-id", content)) |> box |]
    xml.Contains("Include href=\"cid:test-id\"") |> shouldEqual true
    context.IsMtomMessage |> shouldEqual true

[<Fact>]
let ``can deserialize null hexBinary content`` () =
    let value =
        """<?xml version="1.0" encoding="utf-8"?><Body xmlns:xsi="http://www.w3.org/2001/XMLSchema-instance" xmlns:tns="http://test.x-road.eu/" xmlns:test="testns"><tns:Service1><Content xsi:nil="true" /></tns:Service1></Body>"""
        |> deserialize' "Service1"
        |> unbox<BinaryTypes.DefinedTypes.EuXRoadTest.HasHexBinary>
    value.Content |> should be Null

[<Theory>]
[<InlineData("00FFA5")>]
[<InlineData("00ffa5")>]
let ``can deserialize hexBinary content`` (text: string) =
    let value =
        $"""<?xml version="1.0" encoding="utf-8"?><Body xmlns:xsi="http://www.w3.org/2001/XMLSchema-instance" xmlns:tns="http://test.x-road.eu/" xmlns:test="testns"><tns:Service1><Content>%s{text}</Content></tns:Service1></Body>"""
        |> deserialize' "Service1"
        |> unbox<BinaryTypes.DefinedTypes.EuXRoadTest.HasHexBinary>
    value.Content.GetBytes() |> shouldEqual content

[<Fact>]
let ``can deserialize hexBinary content which does not fit into buffer`` () =
    let expected = Array.init 10000 byte
    let text = expected |> Array.map _.ToString("X2") |> System.String.Concat
    let value =
        $"""<?xml version="1.0" encoding="utf-8"?><Body xmlns:xsi="http://www.w3.org/2001/XMLSchema-instance" xmlns:tns="http://test.x-road.eu/" xmlns:test="testns"><tns:Service1><Content>%s{text}</Content></tns:Service1></Body>"""
        |> deserialize' "Service1"
        |> unbox<BinaryTypes.DefinedTypes.EuXRoadTest.HasHexBinary>
    value.Content.GetBytes() |> shouldEqual expected

[<Fact>]
let ``can deserialize base64Binary content`` () =
    let value =
        """<?xml version="1.0" encoding="utf-8"?><Body xmlns:xsi="http://www.w3.org/2001/XMLSchema-instance" xmlns:tns="http://test.x-road.eu/" xmlns:test="testns"><tns:Service2><Content>AP+l</Content></tns:Service2></Body>"""
        |> deserialize' "Service2"
        |> unbox<BinaryTypes.DefinedTypes.EuXRoadTest.HasBase64Binary>
    value.Content.GetBytes() |> shouldEqual content

[<Fact>]
let ``can deserialize multiple hexBinary elements`` () =
    let value =
        """<?xml version="1.0" encoding="utf-8"?><Body xmlns:xsi="http://www.w3.org/2001/XMLSchema-instance" xmlns:tns="http://test.x-road.eu/" xmlns:test="testns"><tns:Service3><Content>00</Content><Content>FFA5</Content><Last>end</Last></tns:Service3></Body>"""
        |> deserialize' "Service3"
        |> unbox<BinaryTypes.DefinedTypes.EuXRoadTest.HasHexBinaryArray>
    value.Content |> Array.map _.GetBytes() |> shouldEqual [| [| 0uy |]; [| 255uy; 165uy |] |]
    value.Last |> shouldEqual "end"
