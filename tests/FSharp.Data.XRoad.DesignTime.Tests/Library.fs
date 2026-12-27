module FSharp.Data.XRoad.DesignTime.Tests.Library

open FSharp.Data.XRoad
open FSharp.Data.XRoad.DesignTime
open FSharp.Data.XRoad.MetaServices
open FSharp.Data.XRoad.Schema
open ProviderImplementation.ProvidedTypes
open System
open System.IO
open System.Text
open System.Xml.Linq
open Xunit

let private client = XRoadMemberIdentifier("EE", "GOV", "123", "client")
let private registry = XRoadMemberIdentifier("EE", "GOV", "456", "registry")

let private multipartBody parts =
    [ for part in parts do
          yield "--parts"
          yield! part
      yield "--parts--"
      yield "" ]
    |> String.concat "\r\n"
    |> Encoding.UTF8.GetBytes

[<Fact>]
let ``The getWsdl attachment is a readable service description after the call completes`` () =
    let description = """<wsdl:definitions xmlns:wsdl="http://schemas.xmlsoap.org/wsdl/" targetNamespace="urn:registry"/>"""
    let envelope = """<s:Envelope xmlns:s="http://schemas.xmlsoap.org/soap/envelope/" xmlns:x="http://x-road.eu/xsd/xroad.xsd">
        <s:Body><x:getWsdlResponse><x:serviceCode>lookup</x:serviceCode><x:serviceVersion>v1</x:serviceVersion></x:getWsdlResponse></s:Body>
    </s:Envelope>"""
    let body = multipartBody [
        [ "Content-Type: text/xml"; "Content-ID: <root>"; ""; envelope ]
        [ "Content-Type: application/wsdl+xml"; "Content-ID: <description>"
          "Content-Transfer-Encoding: base64"; ""; Convert.ToBase64String(Encoding.UTF8.GetBytes(description)) ]
    ]
    let service = XRoadServiceIdentifier(registry, "lookup", "v1")
    let openDescription (uri: Uri) = openWsdlStream uri.AbsoluteUri client service
    // The existing transport accepts an unquoted MIME type parameter.
    let contentType = """multipart/related; type=text/xml; start="<root>"; boundary=parts"""
    let stream, sent = SoapServer.reply contentType body openDescription
    use attachment = stream
    let request = XElement.Parse(Encoding.UTF8.GetString(sent))
    let serviceCode = request.Descendants(XName.Get("serviceCode", "http://x-road.eu/xsd/identifiers")) |> Seq.exactlyOne
    Assert.Equal("getWsdl", serviceCode.Value)
    let document = XDocument.Load(attachment)
    Assert.Equal(XName.Get("definitions", "http://schemas.xmlsoap.org/wsdl/"), document.Root.Name)
    Assert.Equal("urn:registry", document.Root.Attribute(XName.Get("targetNamespace")).Value)

[<Fact>]
let ``Service discovery reads the SOAP part identified by the multipart start parameter`` () =
    let envelope = """<s:Envelope xmlns:s="http://schemas.xmlsoap.org/soap/envelope/"
            xmlns:x="http://x-road.eu/xsd/xroad.xsd" xmlns:id="http://x-road.eu/xsd/identifiers">
        <s:Body><x:listMethodsResponse><x:service>
            <id:xRoadInstance>EE</id:xRoadInstance><id:memberClass>GOV</id:memberClass>
            <id:memberCode>456</id:memberCode><id:subsystemCode>registry</id:subsystemCode>
            <id:serviceCode>lookup</id:serviceCode><id:serviceVersion>v1</id:serviceVersion>
        </x:service></x:listMethodsResponse></s:Body>
    </s:Envelope>"""
    let body = multipartBody [
        [ "Content-ID: <extra>"; ""; "<other/>" ]
        [ "Content-ID: <soap>"; "Content-Type: text/xml"; ""; envelope ]
    ]
    use http = new Http.Client()
    let methods, _ =
        SoapServer.reply """multipart/related; start="<soap>"; boundary=parts""" body (fun uri ->
            http.ListMethods uri client registry)
    Assert.Equal("SERVICE:EE/GOV/456/registry/lookup/v1", (List.exactlyOne methods).ToString())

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
        use http = new Http.Client()
        let schemas = Parser.parseSchema http (Parser.DocumentLocation.FromUri(Uri(path))) definitions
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
    use http = new Http.Client()
    let schema = ProducerDescription.Load(http, document, "en", filter, securityServerUri = Uri(Common.host))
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
