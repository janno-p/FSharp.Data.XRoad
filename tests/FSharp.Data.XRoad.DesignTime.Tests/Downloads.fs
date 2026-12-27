module FSharp.Data.XRoad.DesignTime.Tests.Downloads

open System
open System.Diagnostics
open System.IO
open System.Net
open System.Net.Http
open System.Net.Security
open System.Reflection
open System.Security.Cryptography
open System.Security.Cryptography.X509Certificates
open System.Text
open System.Threading
open System.Threading.Tasks
open System.Xml.Linq
open FSharp.Core.CompilerServices
open FSharp.Data.XRoad
open FSharp.Data.XRoad.SoapServer
open FSharp.Data.XRoadImplementation
open Xunit

let private client = XRoadMemberIdentifier("EE", "GOV", "123", "client")
let private producer = XRoadMemberIdentifier("EE", "GOV", "456")

let private config () =
    let references =
        [| typeof<obj>; typeof<Uri>; typeof<unit>; typeof<XRoadMemberIdentifier> |]
        |> Array.map _.Assembly.Location
        |> Array.distinct
    TypeProviderConfig((fun _ -> true), ReferencedAssemblies = references)

let private apply (provider: ITypeProvider) name arguments =
    let ns = provider.GetNamespaces() |> Array.exactlyOne
    provider.ApplyStaticArguments(ns.ResolveTypeName(name), [| "Fixture" |], arguments)

let private instance provider (uri: Uri) =
    apply provider "LoadXRoadInstance" [| uri.AbsoluteUri; "SUBSYSTEM:EE/GOV/123/client"; false |]

let private generateUsingMetaService provider (schemaBaseUri: string) (uri: Uri) =
    apply provider "GenerateTypesUsingMetaService"
        [| uri.AbsoluteUri; client.ToString(); "SERVICE:EE/GOV/456/registry/lookup/v1"; "en"; ""; schemaBaseUri |]

let private generateFromLocation provider (source: string) =
    apply provider "GenerateTypesUsingServiceDescription" [| source; "en"; "" |]

let private descriptionError (uri: Uri) =
    use provider = new XRoadServiceProvider(config())
    Assert.ThrowsAny<Exception>(fun () -> generateFromLocation provider uri.AbsoluteUri |> ignore)

let private nested name (parent: Type) =
    let child = parent.GetNestedType(name, BindingFlags.Public ||| BindingFlags.DeclaredOnly)
    Assert.NotNull(child)
    child

let private literal name (parent: Type) =
    parent.GetField(name, BindingFlags.Public ||| BindingFlags.Static ||| BindingFlags.DeclaredOnly).GetRawConstantValue() :?> string

let private xml stream (body: string) =
    respond stream "text/xml" (Encoding.UTF8.GetBytes(body))

let private redirect stream location =
    write stream $"HTTP/1.1 307 Temporary Redirect\r\nLocation: {location}\r\nContent-Length: 0\r\nConnection: close\r\n\r\n"

let private clients = """<x:clientList xmlns:x="http://x-road.eu/xsd/xroad.xsd" xmlns:i="http://x-road.eu/xsd/identifiers">
    <x:member><x:id i:objectType="MEMBER"><i:memberClass>GOV</i:memberClass><i:memberCode>456</i:memberCode></x:id><x:name>Agency</x:name></x:member>
    <x:member><x:id i:objectType="SUBSYSTEM"><i:memberClass>GOV</i:memberClass><i:memberCode>456</i:memberCode><i:subsystemCode>registry</i:subsystemCode></x:id></x:member>
    <x:member><x:id i:objectType="SUBSYSTEM"><i:memberClass>GOV</i:memberClass><i:memberCode>456</i:memberCode><i:subsystemCode>other</i:subsystemCode></x:id></x:member>
    <x:member><x:id i:objectType="MEMBER"><i:memberClass>GOV</i:memberClass><i:memberCode>789</i:memberCode></x:id><x:name>Office</x:name></x:member>
</x:clientList>"""

let private central = """<x:centralServiceList xmlns:x="http://x-road.eu/xsd/xroad.xsd" xmlns:i="http://x-road.eu/xsd/identifiers">
    <x:centralService><i:serviceCode>lookupPerson</i:serviceCode></x:centralService>
</x:centralServiceList>"""

let private methods = """<s:Envelope xmlns:s="http://schemas.xmlsoap.org/soap/envelope/"
        xmlns:x="http://x-road.eu/xsd/xroad.xsd" xmlns:i="http://x-road.eu/xsd/identifiers">
    <s:Body><x:listMethodsResponse><x:service>
        <i:xRoadInstance>EE</i:xRoadInstance><i:memberClass>GOV</i:memberClass>
        <i:memberCode>456</i:memberCode><i:subsystemCode>registry</i:subsystemCode>
        <i:serviceCode>lookup</i:serviceCode><i:serviceVersion>v1</i:serviceVersion>
    </x:service></x:listMethodsResponse></s:Body>
</s:Envelope>"""

[<Fact>]
let ``Discovery queries only the selected producer when its services are explored`` () =
    use server = new Server(fun request stream ->
        match request.Method, request.Path with
        | "GET", "/listClients?xRoadInstance=EE" -> xml stream clients
        | "GET", "/listCentralServices?xRoadInstance=EE" -> xml stream central
        | "POST", "/xroad" -> xml stream methods
        | _ -> failwith $"Unexpected {request.Method} {request.Path}")
    use provider = new XRoadInstanceProvider(config())
    let root = instance provider server.Uri
    let producers = root |> nested "Producers"
    let centralServices = root |> nested "CentralServices"
    Assert.Empty(server.Requests)

    let members = producers |> nested "GOV"
    let agency = members |> nested "Agency (456)"
    members |> nested "Office (789)" |> ignore
    let subsystems = agency |> nested "Subsystems"
    subsystems |> nested "other" |> ignore
    let services = subsystems |> nested "registry" |> nested "Services"
    Assert.Equal("MEMBER:EE/GOV/456", agency |> literal "IdentifierString")
    Assert.Single(server.Requests) |> ignore

    let service = services |> nested "lookup/v1"
    Assert.Equal("SERVICE:EE/GOV/456/registry/lookup/v1", service |> literal "IdentifierString")
    Assert.Equal(2, server.Requests.Length)
    let post = server.Requests[1]
    Assert.Contains("SOAPAction:", post.Headers |> List.map _.Trim(), StringComparer.OrdinalIgnoreCase)
    let envelope = XElement.Parse(Encoding.UTF8.GetString(post.Body))
    let clientHeader = envelope.Descendants(XName.Get("client", XmlNamespace.XRoad)) |> Seq.exactlyOne
    Assert.Equal("client", clientHeader.Element(XName.Get("subsystemCode", XmlNamespace.XRoadIdentifiers)).Value)
    let serviceHeader = envelope.Descendants(XName.Get("service", XmlNamespace.XRoad)) |> Seq.exactlyOne
    Assert.Equal("registry", serviceHeader.Element(XName.Get("subsystemCode", XmlNamespace.XRoadIdentifiers)).Value)
    Assert.Equal("listMethods", serviceHeader.Element(XName.Get("serviceCode", XmlNamespace.XRoadIdentifiers)).Value)
    Assert.NotNull(envelope.Element(XName.Get("Body", XmlNamespace.SoapEnv)).Element(XName.Get("listMethods", XmlNamespace.XRoad)))

    let centralService = centralServices |> nested "lookupPerson"
    Assert.Equal("CENTRALSERVICE:EE/lookupPerson", centralService |> literal "IdentifierString")
    Assert.Equal(3, server.Requests.Length)

[<Fact>]
let ``Discovery reuses the member list until refresh or provider disposal`` () =
    use server = new Server(fun _ stream -> xml stream clients)
    let explore provider refresh =
        apply provider "LoadXRoadInstance" [| server.Uri.AbsoluteUri; "MEMBER:EE/GOV/123"; refresh |]
        |> nested "Producers" |> nested "GOV" |> ignore
    do
        use provider = new XRoadInstanceProvider(config())
        explore provider false
        explore provider false
        Assert.Single(server.Requests) |> ignore
        explore provider true
        Assert.Equal(2, server.Requests.Length)
    use next = new XRoadInstanceProvider(config())
    explore next false
    Assert.Equal(3, server.Requests.Length)

[<Fact>]
let ``A slower discovery request cannot replace a refreshed central service list`` () =
    let response code =
        new HttpResponseMessage(HttpStatusCode.OK, Content = new StringContent(central.Replace("lookupPerson", code)))
    use started = new ManualResetEventSlim()
    let original = TaskCompletionSource<HttpResponseMessage>(TaskCreationOptions.RunContinuationsAsynchronously)
    let handler =
        { new HttpClientHandler() with
            override _.SendAsync(_, _) =
                if started.IsSet then Task.FromResult(response "refreshed")
                else
                    started.Set()
                    original.Task }
    use http = new Http.Client(handler = handler)
    let getList = http.ListCentralServices (Uri("https://server.test/")) "EE"
    let pending = Task.Run(fun () -> getList false)
    try
        Assert.True(started.Wait(5000))
        Assert.Equal("refreshed", getList true |> List.exactlyOne)
    finally
        original.SetResult(response "old")
    pending.GetAwaiter().GetResult() |> ignore
    Assert.Equal("refreshed", getList false |> List.exactlyOne)

let private description = """<definitions xmlns="http://schemas.xmlsoap.org/wsdl/" targetNamespace="http://test.x-road.eu/">
    <types><xs:schema xmlns:xs="http://www.w3.org/2001/XMLSchema" targetNamespace="http://test.x-road.eu/">
        <xs:import namespace="http://types.x-road.eu/" schemaLocation="types.xsd"/>
    </xs:schema></types>
</definitions>"""

let private personSchema = """<xs:schema xmlns:xs="http://www.w3.org/2001/XMLSchema" targetNamespace="http://types.x-road.eu/">
    <xs:complexType name="Person"/></xs:schema>"""

let private schemaIncluding location =
    $"""<xs:schema xmlns:xs="http://www.w3.org/2001/XMLSchema" targetNamespace="http://types.x-road.eu/">
        <xs:include schemaLocation="{location}"/></xs:schema>"""

let private assertPerson root =
    root |> nested "DefinedTypes" |> nested "EuXRoadTypes" |> nested "Person" |> ignore

let private generatePerson provider source =
    generateFromLocation provider source |> assertPerson

let private generateInline provider (input: string) =
    apply provider "GenerateTypesFromString" [| input; "en"; "" |]

let private generateInlinePerson provider input =
    generateInline provider input |> assertPerson

let private inlineDefinedTypes provider input =
    generateInline provider input |> nested "DefinedTypes"

let private withLocalFiles (files: (string * string) list) test =
    let folder = Directory.CreateDirectory(Path.Combine(Path.GetTempPath(), $"xroad {Guid.NewGuid()}"))
    try
        for name, text in files do
            let path = Path.Combine(folder.FullName, name)
            Directory.CreateDirectory(Path.GetDirectoryName(path)) |> ignore
            File.WriteAllText(path, text)
        let settings = config()
        settings.ResolutionFolder <- folder.FullName
        use provider = new XRoadServiceProvider(settings)
        test provider
    finally
        folder.Delete(true)

let private withPersonSchema test =
    let path = Path.GetTempFileName()
    try
        File.WriteAllText(path, personSchema)
        use provider = new XRoadServiceProvider(config())
        test provider path
    finally
        File.Delete(path)

[<Fact>]
let ``A relative WSDL starts in the compiler resolution folder and each schema uses its containing file`` () =
    withLocalFiles [
        "services/person.wsdl", description.Replace("types.xsd", "../schemas/types.xsd")
        "schemas/types.xsd", schemaIncluding "details/person.xsd"
        "schemas/details/person.xsd", personSchema
    ] (fun provider -> generatePerson provider "services/person.wsdl")

let private withHttpTargetNamespace test =
    use forbidden = new Server(fun _ stream -> xml stream personSchema)
    test (description.Replace("http://test.x-road.eu/", forbidden.Uri.AbsoluteUri))
    Assert.Empty(forbidden.Requests)

[<Fact>]
let ``Inline WSDL resolves a relative schema in the compiler resolution folder even with an HTTP targetNamespace`` () =
    withHttpTargetNamespace (fun input ->
        withLocalFiles ["types.xsd", personSchema] (fun provider -> generateInlinePerson provider input))

[<Fact>]
let ``Local and inline WSDL block remote XML schemas before sending a request`` () =
    use forbidden = new Server(fun _ stream -> xml stream personSchema)
    let remote = forbidden.Uri.AbsoluteUri + "?token=private-token"
    let wsdl = description.Replace("types.xsd", remote)
    withLocalFiles ["person.wsdl", wsdl; "nested.wsdl", description; "types.xsd", schemaIncluding remote] (fun provider ->
        let blocked (source: string) (generate: ITypeProvider -> string -> unit) input =
            let error = Assert.Throws<InvalidOperationException>(fun () -> generate provider input)
            Assert.Contains(source, error.Message)
            Assert.Contains(forbidden.Uri.Authority, error.Message)
            Assert.DoesNotContain("private-token", error.ToString())
        blocked "inline WSDL" generateInlinePerson wsdl
        blocked "person.wsdl" generatePerson "person.wsdl"
        blocked "types.xsd" generatePerson "nested.wsdl")
    Assert.Empty(forbidden.Requests)

[<Fact>]
let ``Local WSDL and schema files can be reopened exclusively after generation`` () =
    let folder = Directory.CreateDirectory(Path.Combine(Path.GetTempPath(), $"xroad {Guid.NewGuid()}"))
    try
        let wsdl = Path.Combine(folder.FullName, "service.wsdl")
        let schema = Path.Combine(folder.FullName, "types.xsd")
        let doctype = """<!DOCTYPE definitions [<!ENTITY file "types.xsd">]>"""
        File.WriteAllText(wsdl, doctype + description.Replace("types.xsd", "&file;"))
        File.WriteAllText(schema, personSchema)
        use provider = new XRoadServiceProvider(config())
        generatePerson provider wsdl
        for path in [wsdl; schema] do
            use stream = File.Open(path, FileMode.Open, FileAccess.ReadWrite, FileShare.None)
            Assert.True(stream.Length > 0L)
    finally
        folder.Delete(true)

[<Theory>]
[<InlineData("")>]
[<InlineData("?token=abc/private-token")>]
[<InlineData("#section")>]
let ``An absolute file path in inline WSDL stays local even with an HTTP namespace`` (suffix: string) =
    use server = new Server(fun _ stream -> xml stream personSchema)
    withPersonSchema (fun provider path ->
        let document = XDocument.Parse(description)
        document.Root.SetAttributeValue(XName.Get("targetNamespace"), server.Uri.AbsoluteUri)
        let import = document.Descendants(XName.Get("import", XmlNamespace.Xsd)) |> Seq.exactlyOne
        import.SetAttributeValue(XName.Get("schemaLocation"), path + suffix)
        generateInlinePerson provider (document.ToString()))
    Assert.Empty(server.Requests)

[<Fact>]
let ``An import without schemaLocation can use a schema supplied later by another dependency`` () =
    let input = """<definitions xmlns="http://schemas.xmlsoap.org/wsdl/" targetNamespace="urn:service">
        <types xmlns:xs="http://www.w3.org/2001/XMLSchema">
            <xs:schema targetNamespace="urn:consumer">
                <xs:import namespace="http://types.x-road.eu/"/>
            </xs:schema>
            <xs:schema>
                <xs:import namespace="urn:other" schemaLocation="other.xsd"/>
            </xs:schema>
        </types></definitions>"""
    let other = """<xs:schema xmlns:xs="http://www.w3.org/2001/XMLSchema" targetNamespace="urn:other">
        <xs:import namespace="http://types.x-road.eu/" schemaLocation="types.xsd"/></xs:schema>"""
    withLocalFiles ["other.xsd", other; "types.xsd", personSchema] (fun provider ->
        generateInlinePerson provider input)

[<Fact>]
let ``Imports match available schemas after collapsing XML whitespace in namespace attributes`` () =
    let input = """<definitions xmlns="http://schemas.xmlsoap.org/wsdl/" targetNamespace="urn:service">
        <types xmlns:xs="http://www.w3.org/2001/XMLSchema">
            <xs:schema targetNamespace="urn:consumer">
                <xs:import namespace=" &#x9;http://types.x-road.eu/ "/>
            </xs:schema>
            <xs:schema targetNamespace="urn:other">
                <xs:import namespace="http://types.x-road.eu/" schemaLocation=" types&#x9;  file.xsd "/>
            </xs:schema>
        </types></definitions>"""
    let schema = personSchema.Replace("http://types.x-road.eu/", " http://types.x-road.eu/&#xA;")
    withLocalFiles ["types file.xsd", schema] (fun provider -> generateInlinePerson provider input)

[<Fact>]
let ``An inline schema without a targetNamespace follows includes to nested imports`` () =
    let input = """<definitions xmlns="http://schemas.xmlsoap.org/wsdl/" targetNamespace="urn:service">
        <types><xs:schema xmlns:xs="http://www.w3.org/2001/XMLSchema">
            <xs:include schemaLocation="schemas/index.xsd"/>
        </xs:schema></types></definitions>"""
    let index = """<xs:schema xmlns:xs="http://www.w3.org/2001/XMLSchema">
        <xs:import namespace="http://types.x-road.eu/" schemaLocation="types.xsd"/></xs:schema>"""
    withLocalFiles ["schemas/index.xsd", index; "schemas/types.xsd", personSchema] (fun provider ->
        generateInlinePerson provider input)

[<Fact>]
let ``An import without a namespace can use definitions from an inline schema without a targetNamespace`` () =
    let input = """<definitions xmlns="http://schemas.xmlsoap.org/wsdl/" targetNamespace="urn:service">
        <types xmlns:xs="http://www.w3.org/2001/XMLSchema">
            <xs:schema targetNamespace="urn:consumer"><xs:import/></xs:schema>
            <xs:schema><xs:complexType name="Person"/></xs:schema>
        </types></definitions>"""
    use provider = new XRoadServiceProvider(config())
    let types = inlineDefinedTypes provider input |> nested "NoNamespace"
    Assert.Equal("", types |> literal "__TargetNamespace__")
    types |> nested "Person" |> ignore

[<Fact>]
let ``An unnamed schema reserves the namespace groups of schemas and WSDL services`` () =
    let input = """<definitions xmlns="http://schemas.xmlsoap.org/wsdl/" targetNamespace="http://namespace2.no/">
        <types xmlns:xs="http://www.w3.org/2001/XMLSchema">
            <xs:schema><xs:complexType name="Person"/></xs:schema>
            <xs:schema targetNamespace="http://namespace.no/"><xs:complexType name="Company"/></xs:schema>
        </types>
        <service name="Registry"/>
    </definitions>"""
    use provider = new XRoadServiceProvider(config())
    let types = inlineDefinedTypes provider input
    types |> nested "NoNamespace" |> nested "Company" |> ignore
    types |> nested "NoNamespace3" |> nested "Person" |> ignore

[<Fact>]
let ``A shared include without a targetNamespace adopts each including namespace`` () =
    let input = """<definitions xmlns="http://schemas.xmlsoap.org/wsdl/" targetNamespace="urn:service">
        <types xmlns:xs="http://www.w3.org/2001/XMLSchema">
            <xs:schema targetNamespace="http://types.x-road.eu/"><xs:include schemaLocation="common.xsd"/></xs:schema>
            <xs:schema targetNamespace="http://test.x-road.eu/"><xs:include schemaLocation="common.xsd"/></xs:schema>
        </types></definitions>"""
    let common = """<xs:schema xmlns:xs="http://www.w3.org/2001/XMLSchema">
        <xs:complexType name="Name"/>
        <xs:complexType name="Person"><xs:sequence>
            <xs:element name="FullName" type="Name"/>
            <xs:element xmlns="" name="Alias" type="Name"/>
        </xs:sequence></xs:complexType>
    </xs:schema>"""
    withLocalFiles ["common.xsd", common] (fun provider ->
        let types = inlineDefinedTypes provider input
        for group in ["EuXRoadTypes"; "EuXRoadTest"] do
            types |> nested group |> nested "Person" |> ignore)

[<Fact>]
let ``An include that adopts a namespace retains the location of an unresolved import`` () =
    let input = """<definitions xmlns="http://schemas.xmlsoap.org/wsdl/" targetNamespace="urn:service">
        <types><xs:schema xmlns:xs="http://www.w3.org/2001/XMLSchema" targetNamespace="http://types.x-road.eu/">
            <xs:include schemaLocation="common.xsd"/>
        </xs:schema></types></definitions>"""
    let common = """<xs:schema xmlns:xs="http://www.w3.org/2001/XMLSchema">
        <xs:import namespace="urn:missing"/>
    </xs:schema>"""
    withLocalFiles ["common.xsd", common] (fun provider ->
        let error = Assert.Throws<InvalidOperationException>(fun () -> generateInlinePerson provider input)
        Assert.Contains("common.xsd", error.Message)
        Assert.Contains("line 2", error.Message))

[<Fact>]
let ``Local schema references with different queries still identify the same file`` () =
    let input = """<definitions xmlns="http://schemas.xmlsoap.org/wsdl/" targetNamespace="urn:service">
        <types><xs:schema xmlns:xs="http://www.w3.org/2001/XMLSchema" targetNamespace="http://types.x-road.eu/">
            <xs:include schemaLocation="types.xsd"/>
            <xs:include schemaLocation="types.xsd?source=https://example.test/catalog"/>
        </xs:schema></types></definitions>"""
    withLocalFiles ["types.xsd", personSchema] (fun provider -> generateInlinePerson provider input)

[<Fact>]
let ``A remote WSDL can use internal entities without downloading an external DTD`` () =
    use forbidden = new Server(fun _ stream -> xml stream "")
    let doctype = $"""<!DOCTYPE definitions SYSTEM "{forbidden.Uri.AbsoluteUri}" [<!ENTITY file "/types.xsd">]>"""
    use server = new Server(fun request stream ->
        match request.Path with
        | "/xroad" -> xml stream (doctype + description.Replace("types.xsd", "&file;"))
        | "/types.xsd" -> xml stream personSchema
        | _ -> failwith $"Unexpected {request.Path}")
    use provider = new XRoadServiceProvider(config())
    generatePerson provider server.Uri.AbsoluteUri
    Assert.Empty(forbidden.Requests)
    Assert.Equal(2, server.Requests.Length)

[<Fact>]
let ``The provider loads remote WSDL and resolves each XML schema from the final URL`` () =
    use server = new Server(fun request stream ->
        let accepts (mediaType: string) =
            request.Headers |> List.exists (fun header ->
                header.StartsWith("Accept:", StringComparison.OrdinalIgnoreCase) && header.Contains(mediaType))
        match request.Path with
        | "/xroad" -> redirect stream "/descriptions/service.wsdl"
        | "/descriptions/service.wsdl" when accepts "application/wsdl+xml" ->
            respond stream "application/wsdl+xml" (Encoding.UTF8.GetBytes(description))
        | "/descriptions/service.wsdl" -> write stream "HTTP/1.1 406 Not Acceptable\r\nContent-Length: 0\r\n\r\n"
        | "/descriptions/types.xsd" -> redirect stream "../schemas/base.xsd"
        | "/schemas/base.xsd" -> xml stream (schemaIncluding "person.xsd")
        | "/schemas/person.xsd" -> xml stream personSchema
        | _ -> failwith $"Unexpected {request.Path}")
    use provider = new XRoadServiceProvider(config())
    generatePerson provider server.Uri.AbsoluteUri
    Assert.Equal(5, server.Requests.Length)

[<Fact>]
let ``Shared and cyclic schema references download each document once, including a redirected import`` () =
    use server = new Server(fun request stream ->
        match request.Path with
        | "/xroad" -> xml stream description
        | "/types.xsd" -> redirect stream "/version/current.xsd"
        | "/version/current.xsd" -> redirect stream "/schemas/base.xsd"
        | "/schemas/base.xsd" ->
            xml stream """<xs:schema xmlns:xs="http://www.w3.org/2001/XMLSchema" targetNamespace="http://types.x-road.eu/">
                <xs:import namespace="urn:other" schemaLocation="branch/other.xsd"/>
                <xs:include schemaLocation="person.xsd"/></xs:schema>"""
        | "/schemas/branch/other.xsd" ->
            xml stream """<xs:schema xmlns:xs="http://www.w3.org/2001/XMLSchema" targetNamespace="urn:other">
                <xs:import namespace="http://types.x-road.eu/" schemaLocation="../person.xsd"/></xs:schema>"""
        | "/schemas/person.xsd" ->
            xml stream """<xs:schema xmlns:xs="http://www.w3.org/2001/XMLSchema" targetNamespace="http://types.x-road.eu/">
                <xs:include schemaLocation="../types.xsd"/>
                <xs:include schemaLocation="../version/current.xsd"/>
                <xs:include schemaLocation="base.xsd"/>
                <xs:complexType name="Person"/></xs:schema>"""
        | _ -> failwith $"Unexpected {request.Path}")
    use provider = new XRoadServiceProvider(config())
    generatePerson provider server.Uri.AbsoluteUri
    Assert.Equal(6, server.Requests.Length)

[<Fact>]
let ``A schema redirect cycle stops before repeating a request`` () =
    use server = new Server(fun request stream ->
        match request.Path with
        | "/xroad" -> xml stream description
        | "/types.xsd" -> redirect stream "/other.xsd"
        | "/other.xsd" -> redirect stream "/types.xsd#again"
        | _ -> failwith $"Unexpected {request.Path}")
    let error = descriptionError server.Uri
    Assert.Equal(3, server.Requests.Length)
    Assert.Contains("xs:import", error.Message)
    Assert.Contains("redirect", error.Message)

[<Fact>]
let ``An import that points back to the WSDL reports the invalid schema without downloading it again`` () =
    use server = new Server(fun request stream ->
        if request.Path = "/xroad" then redirect stream "/service.wsdl"
        else xml stream (description.Replace("types.xsd", "/xroad")))
    let error = descriptionError server.Uri
    Assert.Contains("XML schema", error.Message)
    Assert.Equal(2, server.Requests.Length)

[<Fact>]
let ``A second redirect cannot send a discovery POST to a different port`` () =
    use forbidden = new Server(fun _ stream -> xml stream methods)
    use server = new Server(fun request stream ->
        redirect stream (if request.Path = "/xroad" then "/next" else forbidden.Uri.AbsoluteUri))
    use http = new Http.Client()
    let error = Assert.Throws<InvalidOperationException>(fun () -> http.ListMethods server.Uri client producer |> ignore)
    Assert.Contains("redirect", error.Message)
    Assert.Equal(2, server.Requests.Length)
    Assert.Equal("POST", server.Requests[1].Method)
    Assert.Equal<byte>(server.Requests[0].Body, server.Requests[1].Body)
    Assert.Empty(forbidden.Requests)

let private certificate () =
    use key = RSA.Create()
    key.KeySize <- 2048
    let request = CertificateRequest("CN=localhost", key, HashAlgorithmName.SHA256, RSASignaturePadding.Pkcs1)
    let names = SubjectAlternativeNameBuilder()
    names.AddIpAddress(IPAddress.Loopback)
    request.CertificateExtensions.Add(names.Build())
    let now = DateTimeOffset.UtcNow
    // Windows TLS needs a private key that Schannel can reopen.
    use cert = request.CreateSelfSigned(now.AddDays(-1.), now.AddDays(1.))
    let pfx = cert.Export(X509ContentType.Pfx)
#if NETFRAMEWORK
    new X509Certificate2(pfx)
#else
    X509CertificateLoader.LoadPkcs12(pfx, null)
#endif

[<Fact>]
let ``Discovery, WSDL, XML schemas and getWsdl reject an untrusted HTTPS server`` () =
    use cert = certificate ()
    use server = new Server((fun _ stream -> xml stream clients), cert)
    use http = new Http.Client()
    let rejected operation call =
        let error = Assert.Throws<HttpRequestException>(Action call)
        Assert.Contains(operation, error.Message)
        Assert.Contains("TLS certificate", error.Message)
    rejected "listClients" (fun () -> http.ListClients server.Uri "EE" false |> ignore)
    rejected "listCentralServices" (fun () -> http.ListCentralServices server.Uri "EE" false |> ignore)
    rejected "listMethods" (fun () -> http.ListMethods server.Uri client producer |> ignore)
    rejected "WSDL" (fun () -> Schema.ProducerDescription.Load(http, server.Uri, "en", []) |> ignore)
    use wsdl = new Server(fun _ stream -> xml stream (description.Replace("types.xsd", server.Uri.AbsoluteUri)))
    rejected "XML schema" (fun () -> Schema.ProducerDescription.Load(http, wsdl.Uri, "en", []) |> ignore)
    use provider = new XRoadServiceProvider(config())
    Assert.ThrowsAny<WebException>(fun () -> generateUsingMetaService provider "" server.Uri |> ignore) |> ignore
    Assert.Empty(server.Requests)

[<Fact>]
let ``An HTTPS download refuses a downgrade before contacting the HTTP server`` () =
    use forbidden = new Server(fun _ stream -> xml stream clients)
    use cert = certificate ()
    use server = new Server((fun request stream ->
        match request.Path with
        | "/xroad" -> xml stream clients
        | "/service.wsdl" -> xml stream (description.Replace("types.xsd", forbidden.Uri.AbsoluteUri))
        | _ -> redirect stream forbidden.Uri.AbsoluteUri), cert)
    // Trust just the fixture certificate on this test client. Leave platform trust unchanged.
    let handler = new HttpClientHandler()
    handler.ServerCertificateCustomValidationCallback <- fun _ actual _ errors ->
        errors = SslPolicyErrors.RemoteCertificateChainErrors && cert.Equals(actual)
    use http = new Http.Client(handler = handler)
    let _, doc = http.LoadDocument "XML" server.Uri
    Assert.Equal("clientList", doc.Root.Name.LocalName)
    let error = Assert.Throws<InvalidOperationException>(fun () -> http.ListClients server.Uri "EE" false |> ignore)
    Assert.Contains("downgrade", error.Message)
    let schemaError = Assert.Throws<InvalidOperationException>(fun () ->
        Schema.ProducerDescription.Load(http, Uri(server.Uri, "service.wsdl"), "en", []) |> ignore)
    Assert.Contains("downgrade", schemaError.Message)
    Assert.Empty(forbidden.Requests)

[<Fact>]
let ``An inline WSDL with an HTTPS namespace has no HTTPS transport`` () =
    use server = new Server(fun _ stream -> xml stream clients)
    let address = UriBuilder(server.Uri, UserName = "user", Password = "secret")
    let input = description.Replace("http://test.x-road.eu/", "https://test.x-road.eu/").Replace("types.xsd", address.Uri.AbsoluteUri)
    use provider = new XRoadServiceProvider(config())
    let error = Assert.Throws<InvalidOperationException>(fun () ->
        generateInline provider input |> ignore)
    Assert.Contains("credentials", error.Message)
    Assert.Contains(server.Uri.Authority, error.Message)
    Assert.DoesNotContain("secret", error.ToString())
    Assert.Empty(server.Requests)

[<Fact>]
let ``An inline WSDL with a relative target namespace cannot trigger a namespace download`` () =
    use forbidden = new Server(fun _ stream -> xml stream personSchema)
    let input = $"""<definitions xmlns="http://schemas.xmlsoap.org/wsdl/" targetNamespace="relative">
        <types><xs:schema xmlns:xs="http://www.w3.org/2001/XMLSchema" targetNamespace="urn:example">
            <xs:import namespace="{forbidden.Uri.AbsoluteUri}"/>
        </xs:schema></types>
    </definitions>"""
    use provider = new XRoadServiceProvider(config())
    let error = Assert.Throws<InvalidOperationException>(fun () ->
        generateInline provider input |> ignore)
    Assert.Empty(forbidden.Requests)
    Assert.Contains("XML schema", error.Message)
    Assert.Contains("inline WSDL", error.Message)
    Assert.Contains(forbidden.Uri.Authority, error.Message)
    Assert.Contains("schemaLocation", error.Message)

[<Fact>]
let ``An unresolved import identifies the containing schema and the missing namespace`` () =
    let schema = """<xs:schema xmlns:xs="http://www.w3.org/2001/XMLSchema" targetNamespace="http://types.x-road.eu/">
        <xs:import namespace="urn:registry:missing"/></xs:schema>"""
    withLocalFiles ["service.wsdl", description; "types.xsd", schema] (fun provider ->
        let error = Assert.Throws<InvalidOperationException>(fun () -> generatePerson provider "service.wsdl")
        Assert.Contains("types.xsd", error.Message)
        Assert.Contains("urn:registry:missing", error.Message)
        Assert.Contains("schemaLocation", error.Message))

[<Theory>]
[<InlineData("details/missing.xsd")>]
[<InlineData("bad%00dir/missing.xsd")>]
let ``An unreadable local include identifies the containing schema and the referenced file`` (reference: string) =
    let schema = schemaIncluding reference
    let wsdl = description.Replace("types.xsd", "private-project;v=1/types.xsd")
    withLocalFiles ["service.wsdl", wsdl; "private-project;v=1/types.xsd", schema] (fun provider ->
        let error = Assert.Throws<InvalidOperationException>(fun () -> generatePerson provider "service.wsdl")
        Assert.Contains("types.xsd", error.Message)
        Assert.Contains("xs:include", error.Message)
        Assert.Contains("missing.xsd", error.Message)
        Assert.DoesNotContain("private-project", error.Message))

[<Theory>]
[<InlineData("<other/>", "schema")>]
[<InlineData("<xs:schema xmlns:xs='http://www.w3.org/2001/XMLSchema' targetNamespace='urn:wrong'/>", "targetNamespace")>]
let ``An invalid nested schema identifies the include and its file`` (document: string) (reason: string) =
    let schema = schemaIncluding "details/person.xsd"
    withLocalFiles ["service.wsdl", description; "types.xsd", schema; "details/person.xsd", document] (fun provider ->
        let error = Assert.Throws<InvalidOperationException>(fun () -> generatePerson provider "service.wsdl")
        Assert.Contains("types.xsd", error.Message)
        Assert.Contains("person.xsd", error.Message)
        Assert.Contains("include", error.Message)
        Assert.Contains(reason, error.Message))

[<Theory>]
[<InlineData("schemas/2026-types.xsd?token=abc/private-token", "2026-types.xsd")>]
[<InlineData("private-project;v=1/types.xsd;jsessionid=private-session", "types.xsd")>]
[<InlineData("//server.test/schemas/private-token", "server.test")>]
let ``A relative schema in a getWsdl attachment requires SchemaBaseUri even with an HTTP targetNamespace`` (reference: string) (expected: string) =
    withHttpTargetNamespace (fun input ->
        let wsdl = input.Replace("types.xsd", reference)
        use provider = new XRoadServiceProvider(config())
        let error = Assert.Throws<InvalidOperationException>(fun () ->
            replyWithWsdl wsdl (generateUsingMetaService provider "") |> ignore)
        Assert.Contains("getWsdl", error.Message)
        Assert.Contains(expected, error.Message)
        Assert.Contains("SchemaBaseUri", error.Message)
        Assert.DoesNotContain("private-", error.ToString()))

[<Fact>]
let ``SchemaBaseUri locates an XML schema beside a local copy of the getWsdl attachment`` () =
    withPersonSchema (fun provider path ->
        let input = description.Replace("types.xsd", Path.GetFileName(path))
        let baseUri = Uri(Uri(path), "service.wsdl").AbsoluteUri
        let root, _ = replyWithWsdl input (generateUsingMetaService provider baseUri)
        assertPerson root)

[<Fact>]
let ``SchemaBaseUri cannot authorize a different server for a getWsdl attachment`` () =
    use forbidden = new Server(fun _ stream -> xml stream personSchema)
    use provider = new XRoadServiceProvider(config())
    let error = Assert.Throws<InvalidOperationException>(fun () ->
        replyWithWsdl description (generateUsingMetaService provider forbidden.Uri.AbsoluteUri) |> ignore)
    Assert.Empty(forbidden.Requests)
    Assert.Contains("getWsdl", error.Message)
    Assert.Contains(forbidden.Uri.Authority, error.Message)

[<Fact>]
let ``A getWsdl attachment retrieved over HTTPS cannot import an HTTP schema`` () =
    use forbidden = new Server(fun _ stream -> xml stream clients)
    let document = XDocument.Parse(description.Replace("types.xsd", forbidden.Uri.AbsoluteUri))
    use http = new Http.Client()
    let error = Assert.Throws<InvalidOperationException>(fun () ->
        Schema.ProducerDescription.Load(http, document, "en", [], securityServerUri = Uri("https://server.test/xroad")) |> ignore)
    Assert.Contains("downgrade", error.Message)
    Assert.Contains("getWsdl", error.Message)
    Assert.Contains("import", error.Message)
    Assert.Contains(forbidden.Uri.Authority, error.Message)
    Assert.Empty(forbidden.Requests)

[<Fact>]
let ``An oversized service description fails before the editor buffers its contents`` () =
    use server = new Server(fun _ stream ->
        write stream "HTTP/1.1 200 OK\r\nContent-Length: 2147483648\r\nConnection: close\r\n\r\n")
    let error = descriptionError server.Uri
    Assert.Contains("WSDL", error.Message)
    Assert.Contains("size limit", error.Message)

[<Fact>]
let ``The download timeout covers a stalled response body and releases the connection`` () =
    use closed = new ManualResetEventSlim()
    use server = new Server(fun _ stream ->
        write stream "HTTP/1.1 200 OK\r\nContent-Length: 500\r\nConnection: close\r\n\r\n<partial>"
        waitForDisconnect stream
        closed.Set())
    use http = new Http.Client(timeout = TimeSpan.FromMilliseconds(500.))
    let timer = Stopwatch.StartNew()
    let error = Assert.Throws<TimeoutException>(fun () -> http.LoadDocument "WSDL" server.Uri |> ignore)
    Assert.Contains("WSDL", error.Message)
    Assert.Contains("timed out", error.Message)
    Assert.True(timer.Elapsed < TimeSpan.FromSeconds(4.))
    Assert.True(closed.Wait(3500))

[<Fact>]
let ``Disposing the discovery provider cancels an outstanding request`` () =
    use received = new ManualResetEventSlim()
    use server = new Server(fun _ stream ->
        received.Set()
        waitForDisconnect stream)
    let provider = new XRoadInstanceProvider(config())
    let producers = instance provider server.Uri |> nested "Producers"
    let pending = Task.Run(fun () -> producers |> literal "<Note>")
    try Assert.True(received.Wait(5000))
    finally (provider :> IDisposable).Dispose()
    Assert.True(pending.Wait(3500))
    Assert.Contains("cancelled", pending.Result)

let private assertRedacted (diagnostic: string) =
    Assert.DoesNotContain("private-", diagnostic, StringComparison.OrdinalIgnoreCase)

let private documentDiagnostic address =
    let error = descriptionError address
    assertRedacted (error.ToString())
    error.Message

let private checkDiagnostic (operation: string) (reason: string) (diagnostic: string) =
    Assert.Contains(operation, diagnostic)
    Assert.Contains(reason, diagnostic)
    assertRedacted diagnostic

[<Theory>]
[<InlineData(false)>]
[<InlineData(true)>]
let ``Local diagnostics omit session identifiers from referenced and containing files`` (exists: bool) =
    let path = "types.xsd;jsessionid=private-session"
    let files = if exists then [path, schemaIncluding "missing.xsd"] else []
    withLocalFiles files (fun provider ->
        let input = description.Replace("types.xsd", path)
        let error = Assert.Throws<InvalidOperationException>(fun () -> generateInlinePerson provider input)
        assertRedacted (error.ToString())
        Assert.Contains("types.xsd", error.Message))

[<Theory>]
[<InlineData("?token=abc/private-token")>]
[<InlineData(";jsessionid=abc%2Fprivate-session")>]
[<InlineData("%3Bjsessionid=abc%2Fprivate-session")>]
let ``A missing absolute schema reports the filename without query or session data`` (suffix: string) =
    let path = Path.Combine(Path.GetTempPath(), string (Guid.NewGuid()), "missing.xsd")
    use provider = new XRoadServiceProvider(config())
    for location in [path; Uri(path).AbsoluteUri] do
        let input = description.Replace("types.xsd", location + suffix)
        let error = Assert.Throws<InvalidOperationException>(fun () -> generateInline provider input |> ignore)
        checkDiagnostic "inline WSDL" "missing.xsd" (error.ToString())

[<Fact>]
let ``A containing schema keeps its diagnostic filename across an escaped separator`` () =
    let input = description.Replace("types.xsd", "types.xsd;jsessionid=abc%2Fprivate-session")
    withLocalFiles ["types.xsd;jsessionid=abc/private-session", schemaIncluding "missing.xsd"] (fun provider ->
        let error = Assert.Throws<InvalidOperationException>(fun () -> generateInline provider input |> ignore)
        checkDiagnostic "types.xsd" "missing.xsd" (error.ToString()))

[<Fact>]
let ``Whitespace around a file URI in schemaLocation is ignored`` () =
    withPersonSchema (fun provider path ->
        generateInlinePerson provider (description.Replace("types.xsd", $" {Uri(path).AbsoluteUri} ")))

[<Fact>]
let ``A blocked network share identifies the server without disclosing its path`` () =
    let input = description.Replace("types.xsd", "file://files.example/private-folder/person.xsd")
    use provider = new XRoadServiceProvider(config())
    let error = Assert.Throws<InvalidOperationException>(fun () -> generateInline provider input |> ignore)
    checkDiagnostic "inline WSDL" "files.example" (error.ToString())

[<Theory>]
[<InlineData("https://private-user:private-password@example.test:bad/service.wsdl")>]
[<InlineData("https:/private-user:private-password@example.test/service.wsdl")>]
let ``A malformed WSDL URL cannot expose credentials in a local file diagnostic`` (url: string) =
    withLocalFiles [] (fun provider ->
        let error = Assert.ThrowsAny<Exception>(fun () -> generateFromLocation provider url |> ignore)
        assertRedacted (error.ToString())
        Assert.Contains("WSDL", error.Message))

[<Fact>]
let ``Providers reject credentials before contacting a security server, WSDL or schema address`` () =
    use forbidden = new Server(fun _ stream -> xml stream "")
    let address = UriBuilder(forbidden.Uri, UserName = "private-user", Password = "private-password").Uri
    use provider = new XRoadInstanceProvider(config())
    let root = instance provider address
    root |> nested "Producers" |> literal "<Note>" |> checkDiagnostic "listClients" "credentials"
    root |> nested "CentralServices" |> literal "<Note>" |> checkDiagnostic "listCentralServices" "credentials"
    documentDiagnostic address |> checkDiagnostic "WSDL" "credentials"
    for location in [address.AbsoluteUri; $"//{address.UserInfo}@{address.Authority}/types.xsd"] do
        use wsdl = new Server(fun _ stream -> xml stream (description.Replace("types.xsd", location)))
        documentDiagnostic wsdl.Uri |> checkDiagnostic "XML schema" "credentials"
    Assert.Empty(forbidden.Requests)

let providerDownloads =
    TheoryData<string>("listClients", "listCentralServices", "listMethods", "WSDL", "XML schema")

let private checkDownloadFailure operation (reason: string) reply =
    let path = "/private-session/xroad?token=private-token"
    let discover select (address: Uri) =
        use provider = new XRoadInstanceProvider(config())
        // Discovery GETs replace the original query with the X-Road instance.
        apply provider "LoadXRoadInstance" [| address.AbsoluteUri; "SUBSYSTEM:private-token/GOV/123/client"; false |]
        |> select |> literal "<Note>"
    let direct _ = reply
    let withDocument (matches: Request -> bool) document request stream =
        if matches request then xml stream document else reply stream
    let handle, diagnose =
        match operation with
        | "listClients" -> direct, discover (nested "Producers")
        | "listCentralServices" -> direct, discover (nested "CentralServices")
        | "listMethods" ->
            let services root = root |> nested "Producers" |> nested "GOV" |> nested "Agency (456)" |> nested "Services"
            withDocument (fun request -> request.Method = "GET") clients, discover services
        | "WSDL" -> direct, documentDiagnostic
        | "XML schema" ->
            let wsdl = description.Replace("types.xsd", "types.xsd?token=private-token")
            withDocument (fun request -> request.Path = path) wsdl, documentDiagnostic
        | _ -> failwith $"Unknown download: {operation}"
    use server = new Server(handle)
    let diagnostic = diagnose (Uri(server.Uri, path))
    let request = Array.last server.Requests
    Assert.Contains("/private-session/", request.Path)
    Assert.Contains("=private-token", request.Path)
    checkDiagnostic operation reason diagnostic

[<Theory>]
[<MemberData(nameof providerDownloads)>]
let ``HTTP failures report the status without the request path, query, reason phrase or body`` operation =
    checkDownloadFailure operation "403" (fun stream ->
        write stream "HTTP/1.1 403 private-reason\r\nContent-Length: 12\r\nConnection: close\r\n\r\nprivate-body")

[<Theory>]
[<MemberData(nameof providerDownloads)>]
let ``Malformed XML diagnostics omit the response content`` operation =
    checkDownloadFailure operation "invalid XML" (fun stream -> xml stream "<private-data></other>")

[<Theory>]
[<InlineData("listClients")>]
[<InlineData("listCentralServices")>]
[<InlineData("listMethods")>]
let ``Discovery reports SOAP faults without displaying the fault text`` operation =
    checkDownloadFailure operation "SOAP fault" (fun stream ->
        xml stream """<s:Envelope xmlns:s="http://schemas.xmlsoap.org/soap/envelope/">
            <s:Body><s:Fault><faultstring>private-data</faultstring></s:Fault></s:Body>
        </s:Envelope>""")

[<Theory>]
[<MemberData(nameof providerDownloads)>]
let ``A redirect to a different origin is rejected before contacting its target`` operation =
    use forbidden = new Server(fun _ stream -> xml stream "")
    let target = Uri(forbidden.Uri, "/private-session?token=private-token")
    checkDownloadFailure operation $"redirect to {target.GetLeftPart(UriPartial.Authority)}" (fun stream -> redirect stream target.AbsoluteUri)
    Assert.Empty(forbidden.Requests)

[<Fact>]
let ``A same-origin redirect cannot add credentials to the WSDL address`` () =
    use server = new Server(fun request stream ->
        let host = request.Headers |> List.find (fun header -> header.StartsWith("Host:", StringComparison.OrdinalIgnoreCase))
        let authority = host.Substring("Host:".Length).Trim()
        redirect stream $"//private-user:private-password@{authority}/forbidden")
    documentDiagnostic server.Uri |> checkDiagnostic "redirect" "credentials"
    Assert.Equal("/xroad", Assert.Single(server.Requests).Path)

[<Fact>]
let ``An XML schema import mismatch omits credentials from both namespaces`` () =
    use server = new Server(fun request stream ->
        if request.Path = "/xroad" then
            xml stream (description.Replace("http://types.x-road.eu/", "https://private-user:secret@expected.test/"))
        else
            xml stream """<xs:schema xmlns:xs="http://www.w3.org/2001/XMLSchema"
                targetNamespace="https://private-user:secret@actual.test/"/>""")
    let error = descriptionError server.Uri
    Assert.Contains("targetNamespace", error.Message)
    Assert.Contains("import", error.Message)
    Assert.Contains("line 3", error.Message)
    Assert.Contains(server.Uri.Authority, error.Message)
    Assert.DoesNotContain("secret", error.ToString())
    Assert.DoesNotContain("private-user", error.ToString())

[<Theory>]
[<InlineData("external:binding", "external")>]
[<InlineData("https://user:secret@external.test/", "qualified name")>]
let ``An unsupported WSDL binding reports the problem without exposing its URI`` (binding: string) (diagnostic: string) =
    use server = new Server(fun _ stream ->
        xml stream $"""<definitions xmlns="http://schemas.xmlsoap.org/wsdl/" targetNamespace="urn:example"
                xmlns:external="https://user:secret@external.test/">
            <service name="service"><port name="lookup" binding="{binding}"/></service>
        </definitions>""")
    let error = descriptionError server.Uri
    Assert.Contains(diagnostic, error.Message, StringComparison.OrdinalIgnoreCase)
    Assert.DoesNotContain("user:secret", error.ToString())

let private checkSchemaError (expected: string) schema =
    use server = new Server(fun _ stream ->
        xml stream $"""<definitions xmlns="http://schemas.xmlsoap.org/wsdl/" targetNamespace="urn:example"
                xmlns:xs="http://www.w3.org/2001/XMLSchema">
            <types>{schema}</types>
        </definitions>""")
    Assert.Contains(expected, documentDiagnostic server.Uri)

let sensitiveReferences =
    TheoryData<string>(
        "https://private-user:private-password@external.test/?token=private-token",
        "//private-user:private-password@external.test/schema",
        "types.xsd?token=private-token",
        "https://external.test/schema?token=private-token",
        "https://external.test/schema;jsessionid=private-session")

[<Fact>]
let ``An invalid nested schema URL reports the reference without exposing the request path`` () =
    checkSchemaError "schemaLocation" """<xs:schema targetNamespace="urn:example">
        <xs:include schemaLocation="https://example.test:bad/private-session"/></xs:schema>"""

[<Theory>]
[<MemberData(nameof sensitiveReferences)>]
let ``An unresolved import omits sensitive parts of the namespace identifier`` (ns: string) =
    checkSchemaError "schemaLocation" $"""<xs:schema targetNamespace="urn:example">
        <xs:import namespace="{ns}"/></xs:schema>"""

[<Theory>]
[<MemberData(nameof sensitiveReferences)>]
let ``An invalid schema attribute cannot echo an authenticated URL in a provider diagnostic`` (value: string) =
    checkSchemaError "elementFormDefault" $"""<xs:schema targetNamespace="urn:example" elementFormDefault="{value}"/>"""

[<Theory>]
[<MemberData(nameof sensitiveReferences)>]
let ``An invalid occurrence count identifies the attribute without quoting the value`` (value: string) =
    checkSchemaError "minOccurs" $"""<xs:schema targetNamespace="urn:example">
        <xs:complexType name="Person"><xs:sequence minOccurs="{value}"/></xs:complexType>
    </xs:schema>"""

[<Theory>]
[<MemberData(nameof sensitiveReferences)>]
let ``An invalid integer enumeration reports the restriction without quoting the value`` (value: string) =
    checkSchemaError "xs:int" $"""<xs:schema targetNamespace="http://types.x-road.eu/">
        <xs:simpleType name="Code"><xs:restriction base="xs:int">
            <xs:enumeration value="{value}"/>
        </xs:restriction></xs:simpleType>
    </xs:schema>"""

[<Theory>]
[<MemberData(nameof sensitiveReferences)>]
let ``Duplicate schema definitions report the local name without exposing the namespace`` (ns: string) =
    checkSchemaError "Person" $"""<xs:schema targetNamespace="{ns}">
        <xs:complexType name="Person"/><xs:complexType name="Person"/>
    </xs:schema>"""

[<Theory>]
[<MemberData(nameof sensitiveReferences)>]
let ``Generated type errors omit credentials from the namespace of an unresolved reference`` (ns: string) =
    let document = $"""<definitions xmlns="http://schemas.xmlsoap.org/wsdl/" targetNamespace="http://test.x-road.eu/">
        <types><xs:schema xmlns:xs="http://www.w3.org/2001/XMLSchema" targetNamespace="http://types.x-road.eu/"
                xmlns:other="{ns}">
            <xs:complexType name="Person"><xs:sequence>
                <xs:element name="Name" type="other:MissingType"/>
            </xs:sequence></xs:complexType>
        </xs:schema></types>
    </definitions>"""
    let check root =
        let error = root |> nested "InvalidTypes" |> nested "EuXRoadTypes" |> nested "Person" |> literal "Errors"
        Assert.Contains("MissingType", error)
        assertRedacted error
    use provider = new XRoadServiceProvider(config())
    generateInline provider document |> check
    use server = new Server(fun _ stream -> xml stream document)
    generateFromLocation provider server.Uri.AbsoluteUri |> check
    let fromAttachment, _ = replyWithWsdl document (generateUsingMetaService provider "")
    check fromAttachment
