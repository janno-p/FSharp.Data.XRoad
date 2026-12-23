module FSharp.Data.XRoad.Serialization.NestedSequence

open FSharp.Data.XRoad
open FSharp.Data.XRoad.Attributes
open FsUnit.Xunit
open FsUnitTyped
open Xunit

type SequenceTypes = GenerateTypesFromString<"""
<wsdl:definitions targetNamespace="http://test.x-road.eu/" xmlns:wsdl="http://schemas.xmlsoap.org/wsdl/" xmlns:tns="http://test.x-road.eu/">
    <wsdl:types>
        <xs:schema targetNamespace="http://test.x-road.eu/" xmlns:xs="http://www.w3.org/2001/XMLSchema">
            <xs:complexType name="WithNestedSequence">
                <xs:sequence>
                    <xs:element name="First" type="xs:string" />
                    <xs:sequence>
                        <xs:element name="Second" type="xs:string" />
                        <xs:sequence>
                            <xs:element name="Third">
                                <xs:complexType>
                                    <xs:sequence>
                                        <xs:element name="Value" type="xs:int" />
                                    </xs:sequence>
                                </xs:complexType>
                            </xs:element>
                        </xs:sequence>
                        <xs:choice>
                            <xs:element name="Fourth" type="xs:string" />
                            <xs:element name="Fifth" type="xs:string" />
                        </xs:choice>
                    </xs:sequence>
                    <xs:element name="Last" type="xs:string" />
                </xs:sequence>
            </xs:complexType>
            <xs:complexType name="WithOptionalNestedSequence">
                <xs:sequence>
                    <xs:element name="First" type="xs:string" />
                    <xs:sequence minOccurs="0">
                        <xs:element name="Second" type="xs:string" />
                        <xs:sequence>
                            <xs:element name="Third" type="xs:int" />
                        </xs:sequence>
                    </xs:sequence>
                    <xs:element name="Last" type="xs:string" />
                </xs:sequence>
            </xs:complexType>
            <xs:complexType name="WithRepeatedNestedSequence">
                <xs:sequence>
                    <xs:element name="First" type="xs:string" />
                    <xs:sequence maxOccurs="unbounded">
                        <xs:element name="Second" type="xs:string" />
                        <xs:element name="Third" type="xs:string" />
                    </xs:sequence>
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
    abstract Service1: [<XRoadElement>] request: SequenceTypes.DefinedTypes.EuXRoadTest.WithNestedSequence -> SequenceTypes.DefinedTypes.EuXRoadTest.WithNestedSequence

    [<XRoadOperation("Service2", "v1", ProtocolVersion = "4.0")>]
    [<XRoadRequest("Service2", PRODUCER_NAMESPACE)>]
    [<XRoadResponse("Service2Response", PRODUCER_NAMESPACE)>]
    abstract Service2: [<XRoadElement>] request: SequenceTypes.DefinedTypes.EuXRoadTest.WithOptionalNestedSequence -> SequenceTypes.DefinedTypes.EuXRoadTest.WithOptionalNestedSequence

let internal serialize = serialize typeof<IServices> PRODUCER_NAMESPACE
let internal serialize' = serialize (SerializerContext())

let internal deserialize = deserialize typeof<IServices>
let deserialize' = deserialize (SerializerContext())

let private body content =
    $"""<?xml version="1.0" encoding="utf-8"?><Body xmlns:xsi="http://www.w3.org/2001/XMLSchema-instance" xmlns:tns="http://test.x-road.eu/" xmlns:test="testns">%s{content}</Body>"""

/// Deserializes given content and returns the same value serialized as request.
let private roundtrip serviceName content =
    let value = body $"<tns:%s{serviceName}>%s{content}</tns:%s{serviceName}>" |> deserialize' serviceName
    serialize' serviceName [| value |]

let private request serviceName content =
    body $"<tns:%s{serviceName}><request>%s{content}</request></tns:%s{serviceName}>"

[<Fact>]
let ``elements of nested sequence are properties of the type`` () =
    let typ = typeof<SequenceTypes.DefinedTypes.EuXRoadTest.WithNestedSequence>
    typ.GetProperties() |> Array.sortBy _.MetadataToken |> Array.map _.Name
    |> shouldEqual [| "First"; "Second"; "Third"; "Choice1"; "Last" |]
    typ.GetProperty("Second").PropertyType |> shouldEqual typeof<string>

[<Fact>]
let ``elements of optional nested sequence are optional`` () =
    let typ = typeof<SequenceTypes.DefinedTypes.EuXRoadTest.WithOptionalNestedSequence>
    typ.GetProperty("First").PropertyType |> shouldEqual typeof<string>
    typ.GetProperty("Second") |> should not' (be Null)
    typ.GetProperty("Second").PropertyType |> shouldEqual typeof<Optional.Option<string>>
    typ.GetProperty("Third").PropertyType |> shouldEqual typeof<Optional.Option<int>>

[<Fact>]
let ``can serialize and deserialize nested sequence`` () =
    let content = "<First>1</First><Second>2</Second><Third><Value>3</Value></Third><Fifth>5</Fifth><Last>6</Last>"
    roundtrip "Service1" content |> shouldEqual (request "Service1" content)

[<Theory>]
[<InlineData("<First>1</First><Second>2</Second><Third>3</Third><Last>4</Last>")>]
[<InlineData("<First>1</First><Last>4</Last>")>]
let ``can serialize and deserialize optional nested sequence`` (content: string) =
    roundtrip "Service2" content |> shouldEqual (request "Service2" content)

[<Fact>]
let ``repeated nested sequence is reported as invalid type`` () =
    let assembly = typeof<SequenceTypes.DefinedTypes.EuXRoadTest.WithNestedSequence>.Assembly
    let typ = assembly.GetTypes() |> Array.find (fun t -> t.Name = "WithRepeatedNestedSequence")
    let errors = typ.GetField("Errors")
    errors |> should not' (be Null)
    errors.GetRawConstantValue() |> shouldEqual (box "Not implemented: repeated sequence in sequence.")
