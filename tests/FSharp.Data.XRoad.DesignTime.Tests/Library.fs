module FSharp.Data.XRoad.DesignTime.Tests.Library

open FSharp.Data.XRoad
open FSharp.Data.XRoad.DesignTime
open FSharp.Data.XRoad.MetaServices
open FSharp.Data.XRoad.Schema
open ProviderImplementation.ProvidedTypes
open System.IO
open System.Xml.Linq
open Xunit

[<Fact>]
let ``An included XML schema with a numeric URI fragment is distinct from an inline schema`` () =
    let path = Path.GetTempFileName()
    try
        File.WriteAllText(path, """
            <xs:schema targetNamespace="urn:test" xmlns:xs="http://www.w3.org/2001/XMLSchema">
                <xs:complexType name="Included" />
            </xs:schema>""")
        let definitions = XElement.Parse("""
            <wsdl:definitions xmlns:wsdl="http://schemas.xmlsoap.org/wsdl/" xmlns:xs="http://www.w3.org/2001/XMLSchema">
                <wsdl:types>
                    <xs:schema targetNamespace="urn:test">
                        <xs:include schemaLocation="#0" />
                        <xs:complexType name="Inline" />
                    </xs:schema>
                </wsdl:types>
            </wsdl:definitions>""")
        let schemas = Parser.parseSchema (System.Uri(path).AbsoluteUri) definitions
        let types = schemas["urn:test"].Types
        Assert.Contains(XName.Get("Inline", "urn:test"), types.Keys)
        Assert.Contains(XName.Get("Included", "urn:test"), types.Keys)
    finally
        File.Delete(path)

let private generateTypesFiltered filter serviceId =
    Assert.SkipWhen(System.String.IsNullOrWhiteSpace Common.host, "Set Host in appsettings.user.json to run the X-Road integration tests.")
    let clientId = "SUBSYSTEM:ee-dev/GOV/70000310/kir-arendus" |> XRoadMemberIdentifier.Parse
    use stream = openWsdlStream Common.host clientId serviceId
    let document = XDocument.Load(stream)
    let schema = ProducerDescription.Load(document, "en", filter)
    let asm = ProvidedAssembly()
    let serviceTy = ProvidedTypeDefinition(asm, "FSharp.Data.XRoad", "GenerateTypesUsingMetaService", Some typeof<obj>, isErased=false)
    serviceTy.AddMembers(Builder.buildServiceTypeMembers schema)
    asm.AddTypes([serviceTy])

let private generateTypes =
    generateTypesFiltered []

[<Fact>]
let rr () =
    let producerId = "SUBSYSTEM:ee-dev/GOV/70008440/rr" |> XRoadMemberIdentifier.Parse
    let serviceId = XRoadServiceIdentifier(producerId, "RRAddress", "v1")
    generateTypes serviceId

[<Fact>]
let estat () =
    let producerId = "SUBSYSTEM:ee-dev/GOV/70000332/estat" |> XRoadMemberIdentifier.Parse
    let serviceId = XRoadServiceIdentifier(producerId, "SubmitData", "v1")
    generateTypes serviceId

[<Fact>]
let ehis () =
    let producerId = "SUBSYSTEM:ee-dev/GOV/70000740/ehis" |> XRoadMemberIdentifier.Parse
    let serviceId = XRoadServiceIdentifier(producerId, "eeIsikukaart", "v1")
    generateTypesFiltered ["eeIsikukaart"] serviceId

[<Fact>]
let kutseregister () =
    let producerId = "SUBSYSTEM:ee-dev/COM/10126529/kutseregister" |> XRoadMemberIdentifier.Parse
    let serviceId = XRoadServiceIdentifier(producerId, "kutsetunnistus", "v2")
    generateTypes serviceId

[<Fact>]
let kma () =
    let producerId = "SUBSYSTEM:ee-dev/GOV/70008747/itdak" |> XRoadMemberIdentifier.Parse
    let serviceId = XRoadServiceIdentifier(producerId, "isikut_toendavate13", "v1")
    generateTypesFiltered ["isikut_toendavate13"] serviceId

[<Fact>]
let ``kp saatmine`` () =
    let producerId = "SUBSYSTEM:ee-dev/GOV/74000091/kirst" |> XRoadMemberIdentifier.Parse
    let serviceId = XRoadServiceIdentifier(producerId, "kp_saatmine", "v1")
    generateTypesFiltered ["kp_saatmine"] serviceId
