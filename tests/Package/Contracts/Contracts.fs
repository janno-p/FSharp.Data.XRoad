namespace Contracts

open FSharp.Data.XRoad

type Local = GenerateTypesUsingServiceDescription<"Person.wsdl", AllowedSchemaOrigins = "">

type Inline = GenerateTypesFromString<"""
<definitions xmlns="http://schemas.xmlsoap.org/wsdl/" targetNamespace="http://test.x-road.eu/">
    <types>
        <xs:schema xmlns:xs="http://www.w3.org/2001/XMLSchema" targetNamespace="http://test.x-road.eu/">
            <xs:include schemaLocation="schemas/Types.xsd"/>
        </xs:schema>
    </types>
</definitions>""">
