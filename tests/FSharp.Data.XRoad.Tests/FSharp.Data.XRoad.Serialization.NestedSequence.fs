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
            <xs:complexType name="WithOptionalOuterSequence">
                <xs:sequence minOccurs="0">
                    <xs:sequence>
                        <xs:element name="Value" type="xs:string" />
                    </xs:sequence>
                </xs:sequence>
            </xs:complexType>
            <xs:complexType name="WithOptionalChoice">
                <xs:sequence>
                    <xs:sequence minOccurs="0">
                        <xs:choice>
                            <xs:element name="A" type="xs:string" />
                            <xs:element name="B" type="xs:string" />
                            <xs:sequence>
                                <xs:sequence minOccurs="0">
                                    <xs:element name="C" type="xs:string" />
                                </xs:sequence>
                                <xs:element name="D" type="xs:string" />
                            </xs:sequence>
                        </xs:choice>
                    </xs:sequence>
                    <xs:element name="Last" type="xs:string" />
                </xs:sequence>
            </xs:complexType>
            <xs:complexType name="WithExcludedSequence">
                <xs:sequence>
                    <xs:sequence minOccurs="0" maxOccurs="0">
                        <xs:element name="Never" type="xs:string" />
                    </xs:sequence>
                    <xs:element name="Last" type="xs:string" />
                </xs:sequence>
            </xs:complexType>
            <xs:element name="Item">
                <xs:complexType>
                    <xs:sequence>
                        <xs:element name="Value" type="xs:string" />
                    </xs:sequence>
                </xs:complexType>
            </xs:element>
            <xs:complexType name="WithDuplicateNames">
                <xs:sequence>
                    <xs:element name="A" type="xs:string" />
                    <xs:element ref="tns:Item" />
                    <xs:sequence>
                        <xs:element name="B" type="xs:string" />
                        <xs:element name="A" type="xs:string" />
                        <xs:element ref="tns:Item" />
                    </xs:sequence>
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
            <xs:complexType name="WithRepeatedChoiceSequence">
                <xs:sequence>
                    <xs:choice>
                        <xs:sequence maxOccurs="unbounded">
                            <xs:element name="Item" type="xs:string" />
                        </xs:sequence>
                        <xs:element name="Other" type="xs:string" />
                    </xs:choice>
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

    [<XRoadOperation("DuplicateNames", "v1", ProtocolVersion = "4.0")>]
    [<XRoadRequest("DuplicateNames", PRODUCER_NAMESPACE)>]
    [<XRoadResponse("DuplicateNamesResponse", PRODUCER_NAMESPACE)>]
    abstract DuplicateNames: [<XRoadElement>] request: SequenceTypes.DefinedTypes.EuXRoadTest.WithDuplicateNames -> SequenceTypes.DefinedTypes.EuXRoadTest.WithDuplicateNames

    [<XRoadOperation("OptionalOuter", "v1", ProtocolVersion = "4.0")>]
    [<XRoadRequest("OptionalOuter", PRODUCER_NAMESPACE)>]
    [<XRoadResponse("OptionalOuterResponse", PRODUCER_NAMESPACE)>]
    abstract OptionalOuter: [<XRoadElement>] request: SequenceTypes.DefinedTypes.EuXRoadTest.WithOptionalOuterSequence -> SequenceTypes.DefinedTypes.EuXRoadTest.WithOptionalOuterSequence

    [<XRoadOperation("OptionalChoice", "v1", ProtocolVersion = "4.0")>]
    [<XRoadRequest("OptionalChoice", PRODUCER_NAMESPACE)>]
    [<XRoadResponse("OptionalChoiceResponse", PRODUCER_NAMESPACE)>]
    abstract OptionalChoice: [<XRoadElement>] request: SequenceTypes.DefinedTypes.EuXRoadTest.WithOptionalChoice -> SequenceTypes.DefinedTypes.EuXRoadTest.WithOptionalChoice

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
    assertPropertyType typ "Second" typeof<string>

[<Fact>]
let ``elements of optional nested sequence are optional`` () =
    let typ = typeof<SequenceTypes.DefinedTypes.EuXRoadTest.WithOptionalNestedSequence>
    assertPropertyType typ "First" typeof<string>
    assertPropertyType typ "Second" typeof<Optional.Option<string>>
    assertPropertyType typ "Third" typeof<Optional.Option<int>>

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
let ``an optional outer sequence can omit all nested elements`` () =
    assertPropertyType typeof<SequenceTypes.DefinedTypes.EuXRoadTest.WithOptionalOuterSequence> "Value" typeof<Optional.Option<string>>
    roundtrip "OptionalOuter" "" |> shouldEqual (body "<tns:OptionalOuter><request /></tns:OptionalOuter>")

[<Theory>]
[<InlineData("<Last>3</Last>")>]
[<InlineData("<A>1</A><Last>3</Last>")>]
[<InlineData("<B>2</B><Last>3</Last>")>]
[<InlineData("<C>1</C><D>2</D><Last>3</Last>")>]
[<InlineData("<D>2</D><Last>3</Last>")>]
let ``an optional sequence can contain a choice before a required element`` (content: string) =
    roundtrip "OptionalChoice" content |> shouldEqual (request "OptionalChoice" content)

[<Fact>]
let ``a sequence with zero allowed occurrences adds no properties`` () =
    let typ = typeof<SequenceTypes.DefinedTypes.EuXRoadTest>.GetNestedType("WithExcludedSequence")
    typ |> should not' (be Null)
    typ.GetProperties() |> Array.map _.Name |> shouldEqual [| "Last" |]

[<Fact>]
let ``identically named elements keep their XML names and distinct values`` () =
    let content = "<A>first</A><tns:Item><Value>1</Value></tns:Item><B>middle</B><A>last</A><tns:Item><Value>2</Value></tns:Item>"
    roundtrip "DuplicateNames" content |> shouldEqual (request "DuplicateNames" content)

[<Theory>]
[<InlineData("WithRepeatedNestedSequence", "sequence")>]
[<InlineData("WithRepeatedChoiceSequence", "choice")>]
let ``repeated nested sequence is reported as invalid type`` (name: string, parent: string) =
    let typ = typeof<SequenceTypes.InvalidTypes.EuXRoadTest>.GetNestedType(name)
    typ |> should not' (be Null)
    let errors = typ.GetField("Errors")
    errors |> should not' (be Null)
    errors.GetRawConstantValue() |> shouldEqual (box $"Not implemented: repeated sequence in {parent}.")
