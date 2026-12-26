namespace Contracts

open FSharp.Data.XRoad

type Local = GenerateTypesUsingServiceDescription<"Person.wsdl">

type Inline = GenerateTypesFromString<"""
<definitions xmlns="http://schemas.xmlsoap.org/wsdl/" targetNamespace="http://test.x-road.eu/">
    <types>
        <xs:schema xmlns:xs="http://www.w3.org/2001/XMLSchema" targetNamespace="http://test.x-road.eu/">
            <xs:complexType name="Greeting">
                <xs:sequence>
                    <xs:element name="Text" type="xs:string"/>
                </xs:sequence>
            </xs:complexType>
        </xs:schema>
    </types>
</definitions>""">
