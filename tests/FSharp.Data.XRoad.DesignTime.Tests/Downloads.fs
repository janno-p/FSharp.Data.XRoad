module FSharp.Data.XRoad.DesignTime.Tests.Downloads

open System
open System.Diagnostics
open System.IO
open System.Net
open System.Net.Http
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

let private options origins : Schema.GenerationOptions =
    { LanguageCode = "en"
      OperationFilter = []
      AllowedSchemaOrigins = Http.parseSchemaOrigins origins
      TrustedCertificate = None }

let private config () =
    let references =
        [| typeof<obj>; typeof<Uri>; typeof<HttpClient>; typeof<unit>; typeof<XRoadMemberIdentifier> |]
        |> Array.map _.Assembly.Location
        |> Array.distinct
    TypeProviderConfig((fun _ -> true), ReferencedAssemblies = references)

let private apply (provider: ITypeProvider) name arguments =
    let ns = provider.GetNamespaces() |> Array.exactlyOne
    provider.ApplyStaticArguments(ns.ResolveTypeName(name), [| "Fixture" |], arguments)

let private instanceWithCertificate provider (fingerprint: string) (uri: Uri) =
    apply provider "LoadXRoadInstance" [| uri.AbsoluteUri; "SUBSYSTEM:EE/GOV/123/client"; false; fingerprint |]

let private instance provider = instanceWithCertificate provider ""

let private generateForServiceWithCertificate provider (fingerprint: string) (service: string) (origins: string) (schemaBaseUri: string) (uri: Uri) =
    apply provider "GenerateTypesUsingMetaService"
        [| uri.AbsoluteUri; client.ToString(); service; "en"; ""; schemaBaseUri; origins; fingerprint |]

let private lookup = "SERVICE:EE/GOV/456/registry/lookup/v1"
let private generateForService provider = generateForServiceWithCertificate provider ""
let private generateUsingMetaServiceWithOrigins provider = generateForService provider lookup
let private generateUsingMetaService provider = generateUsingMetaServiceWithOrigins provider ""

let private generateFromLocationWithCertificate provider (fingerprint: string) (origins: string) (source: string) =
    apply provider "GenerateTypesUsingServiceDescription" [| source; "en"; ""; origins; fingerprint |]

let private generateFromLocationWithOrigins provider = generateFromLocationWithCertificate provider ""

let private generateFromLocation provider = generateFromLocationWithOrigins provider ""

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

let private central = """<x:centralServiceList xmlns:x="http://x-road.eu/xsd/xroad.xsd" xmlns:i="http://x-road.eu/xsd/identifiers">
    <x:centralService><i:serviceCode>lookupPerson</i:serviceCode></x:centralService>
</x:centralServiceList>"""

let private methods = listMethodsResponse "registry" "v1"

let private checkGetWsdlAsync (provider: XRoadInstanceProvider) (service: Type) =
    let calls =
        service.GetMethods(BindingFlags.Public ||| BindingFlags.Static ||| BindingFlags.DeclaredOnly)
        |> Array.filter (fun m -> m.Name = "GetWsdlAsync")
        |> Array.sortBy (fun m -> m.GetParameters().Length)
    let runtimeType = provider.TargetContext.ConvertTargetTypeToSource
    Assert.Equal(2, calls.Length)
    for call, expected in Array.zip calls [| [typeof<HttpClient>]; [typeof<HttpClient>; typeof<Uri>] |] do
        Assert.Equal(typeof<Task<string>>, runtimeType call.ReturnType)
        let parameters = call.GetParameters()
        Assert.Equal<Type>(expected @ [typeof<CancellationToken>], parameters |> Array.map (fun p -> runtimeType p.ParameterType))
        Assert.True((Array.last parameters).IsOptional)
        let arguments = parameters |> Array.map (fun p -> Quotations.Expr.Var(Quotations.Var(p.Name, p.ParameterType)))
        (provider :> ITypeProvider).GetInvokerExpression(call, arguments) |> ignore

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
    checkGetWsdlAsync provider service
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
        apply provider "LoadXRoadInstance" [| server.Uri.AbsoluteUri; "MEMBER:EE/GOV/123"; refresh; "" |]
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
    let getList = http.ListCentralServices (Http.SecurityServer(Uri("https://server.test/"))) "EE"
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

let private wsdlWithSchema schema =
    $"""<definitions xmlns="http://schemas.xmlsoap.org/wsdl/" targetNamespace="urn:service">
        <types>{schema}</types></definitions>"""

let private schemaReferences (location: string) =
    [ "xs:import", description.Replace("types.xsd", location)
      "xs:include", wsdlWithSchema (schemaIncluding location) ]

let private assertRedacted (diagnostic: string) =
    Assert.DoesNotContain("private-", diagnostic, StringComparison.OrdinalIgnoreCase)

let private checkDiagnostic (operation: string) (reason: string) (diagnostic: string) =
    Assert.Contains(operation, diagnostic)
    Assert.Contains(reason, diagnostic)
    assertRedacted diagnostic

let private wsdlWithSchemaRedirect (destination: Uri) (request: Request) stream =
    match request.Path with
    | "/xroad" -> xml stream description
    | "/types.xsd" -> redirect stream destination.AbsoluteUri
    | _ -> failwith $"Unexpected {request.Path}"

let private assertPerson root =
    root |> nested "DefinedTypes" |> nested "EuXRoadTypes" |> nested "Person" |> ignore

let private generatePerson provider source =
    generateFromLocation provider source |> assertPerson

let private generateInlineWithOrigins provider (origins: string) (input: string) =
    apply provider "GenerateTypesFromString" [| input; "en"; ""; origins |]

let private generateInline provider = generateInlineWithOrigins provider ""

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
let ``AllowedSchemaOrigins permits imports and includes for local, inline, remote and getWsdl descriptions`` () =
    use types = new Server(fun _ stream -> xml stream personSchema)
    use index = new Server(fun _ stream -> xml stream (schemaIncluding types.Uri.AbsoluteUri))
    let origins = $"HTTP://{index.Uri.Authority}, http://{types.Uri.Authority}"
    let wsdl = description.Replace("types.xsd", index.Uri.AbsoluteUri)
    use remote = new Server(fun _ stream -> xml stream wsdl)
    withLocalFiles ["service.wsdl", wsdl] (fun provider ->
        generateFromLocationWithOrigins provider origins "service.wsdl" |> assertPerson
        generateInlineWithOrigins provider origins wsdl |> assertPerson
        generateFromLocationWithOrigins provider origins remote.Uri.AbsoluteUri |> assertPerson
        let generate = generateUsingMetaServiceWithOrigins provider origins index.Uri.AbsoluteUri
        let root, _ = replyWithWsdl description generate
        assertPerson root
        // A second use of the same type name and WSDL must respect the new permissions.
        Assert.Throws<InvalidOperationException>(fun () -> generateInlinePerson provider wsdl) |> ignore)
    Assert.Equal(4, index.Requests.Length)
    Assert.Equal(4, types.Requests.Length)

[<Fact>]
let ``An allowed remote XML schema cannot include a local file`` () =
    withPersonSchema (fun provider path ->
        use remote = new Server(fun _ stream -> xml stream (schemaIncluding (Uri(path).AbsoluteUri)))
        let input = description.Replace("types.xsd", remote.Uri.AbsoluteUri)
        let origin = remote.Uri.GetLeftPart(UriPartial.Authority)
        let error = Assert.Throws<InvalidOperationException>(fun () ->
            generateInlineWithOrigins provider origin input |> ignore)
        Assert.Contains("xs:include", error.Message)
        Assert.Contains("local file", error.Message)
        Assert.DoesNotContain(path, error.ToString()))

[<Fact>]
let ``A rewritten hostname cannot grant implicit WSDL access or match an authorized schema origin`` () =
    use forbidden = new Server(fun _ stream -> xml stream personSchema)
    let alias = $"http://loopback:{forbidden.Uri.Port}/document"
    use provider = new XRoadServiceProvider(config())
    let blocked load =
        let error = Assert.Throws<InvalidOperationException>(Action load)
        Assert.Contains("host", error.Message)
        Assert.Empty(forbidden.Requests)
    blocked (fun () -> generateFromLocation provider alias |> ignore)
    let origins = $"http://localhost:{forbidden.Uri.Port}"
    let input = description.Replace("types.xsd", alias)
    blocked (fun () -> generateInlineWithOrigins provider origins input |> ignore)
    use redirector = new Server(fun _ stream -> redirect stream alias)
    blocked (fun () -> generateFromLocationWithOrigins provider origins redirector.Uri.AbsoluteUri |> ignore)
    let error = Assert.Throws<InvalidOperationException>(fun () ->
        generateUsingMetaServiceWithOrigins provider origins alias forbidden.Uri |> ignore)
    Assert.Contains("SchemaBaseUri", error.Message)
    Assert.Empty(forbidden.Requests)

// Pass the original spelling to every entry point. Uri.AbsoluteUri can already have
// discarded the character or rewritten the host that the provider needs to check.
let private hostOriginCases includeInvalidUris =
    let cases = TheoryData<string, bool>()
    for origin in
        [ "https://schemas.example.org"; "HTTP://LOCALHOST:80"; "http://127.0.0.1:8080"
          "https://[::1]:443"; "https://[2001:db8::1]:8443"
          "https://eu--schemas.example.org"; "https://μ.example"
          "https://bücher.example"; "https://xn--bcher-kva.example"
          "https://eu--schemas.bücher.xn--bcher-kva.example" ] do
        cases.Add(origin, true)
    for origin in
        [ "https://-invalid.example.org"; "https://schemas-.example.org"; "https://bad_label.example.org"
          "https://sche\u202Emas.example.org"; "https://sche\u200Bmas.example.org"; "https://sche\u00ADmas.example.org"
          "https://sche\u034Fmas.example.org"; "https://sche\uFE0Fmas.example.org"; "https://\u00B5.example"
          "https://a\u094D\u200Db.example"; "http://loopback:8080"; "http://127.1"
          "https://[::1%]"; "https://[::1%25zone]"; "http://[::1/64]:8080" ] do
        // .NET Framework can construct some URIs (such as an IPv6 prefix) that .NET rejects.
        if includeInvalidUris || (Uri.TryCreate(origin, UriKind.Absolute) |> fst) then
            cases.Add(origin, false)
    cases

let configuredHostOrigins = hostOriginCases true
let resolvedHostOrigins = hostOriginCases false

let private checkHost accepted (reason: string) check =
    if accepted then check ()
    else
        let error = Assert.Throws<InvalidOperationException>(Action check)
        Assert.Contains(reason, error.Message)

let private checkOriginEntry accepted (entry: string) provider (uri: Uri) =
    let generate () =
        generateFromLocationWithOrigins provider $"https://first.example, {entry}" uri.AbsoluteUri
    if accepted then generate () |> assertPerson
    else
        let error = Assert.Throws<InvalidOperationException>(fun () -> generate () |> ignore)
        checkDiagnostic "AllowedSchemaOrigins" "entry 2" (error.ToString())
        Assert.Contains("https://", error.Message)

[<Theory>]
[<MemberData(nameof configuredHostOrigins)>]
let ``AllowedSchemaOrigins and SchemaBaseUri validate the host before downloading`` (origin: string, accepted: bool) =
    let wsdl = wsdlWithSchema personSchema
    use server = new Server(fun request stream ->
        if request.Method = "POST" then
            let contentType, body = wsdlResponse wsdl
            respond stream contentType body
        else xml stream wsdl)
    use provider = new XRoadServiceProvider(config())
    checkOriginEntry accepted origin provider server.Uri
    checkHost accepted "SchemaBaseUri" (fun () ->
        generateUsingMetaService provider (origin + "/schemas/") server.Uri |> assertPerson)
    if accepted then Assert.Equal<string>([ "GET"; "POST" ], server.Requests |> Array.map _.Method)
    else Assert.Empty(server.Requests)

// Intercept permitted requests before DNS resolution, including internationalized and IPv6 hosts.
let private withRecordedRequests (expected: string list) respondTo check =
    let paths = ResizeArray<string>()
    let handler =
        { new HttpClientHandler() with
            override _.SendAsync(request, _) =
                let path = request.RequestUri.AbsolutePath
                paths.Add(path)
                Task.FromResult(respondTo path) }
    use http = new Http.Client(handler = handler)
    check http
    Assert.Equal<string>(expected, paths)

let private xmlResponse (body: string) =
    new HttpResponseMessage(Content = new StringContent(body, Encoding.UTF8, "text/xml"))

[<Theory>]
[<MemberData(nameof resolvedHostOrigins)>]
let ``Original WSDL and security server addresses validate the host before sending`` (origin: string, accepted: bool) =
    let reply = function
        | "/service.wsdl" -> xmlResponse (wsdlWithSchema personSchema)
        | "/listClients" -> xmlResponse clients
        | "/listCentralServices" -> xmlResponse central
        | "/listMethods" -> xmlResponse methods
        | "/getWsdl" -> wsdlHttpResponse (wsdlWithSchema personSchema)
        | path -> failwith $"Unexpected {path}"
    let expected = [ "/service.wsdl"; "/listClients"; "/listCentralServices"; "/listMethods"; "/getWsdl" ]
    withRecordedRequests (if accepted then expected else []) reply (fun http ->
        let check call = checkHost accepted "Invalid HTTP host" call
        let address path = Uri(origin + path)
        check (fun () -> Schema.ProducerDescription.Load(http, address "/service.wsdl", options "") |> ignore)
        let server = Http.SecurityServer(address "/xroad")
        check (fun () -> http.ListClients server "EE" false |> ignore)
        check (fun () -> http.ListCentralServices server "EE" false |> ignore)
        check (fun () -> http.ListMethods (Http.SecurityServer(address "/listMethods")) client producer |> ignore)
        check (fun () -> http.GetWsdl (Http.SecurityServer(address "/getWsdl")) client (XRoadServiceIdentifier(producer, "lookup")) |> ignore))

[<Theory>]
[<MemberData(nameof resolvedHostOrigins)>]
let ``Imports, includes and redirects validate the target host before sending`` (origin: string, accepted: bool) =
    let source = if accepted then Uri(origin + "/service.wsdl") else Uri("http://source.example/service.wsdl")
    let target = origin + "/types.xsd"
    for _, input in schemaReferences target do
        withRecordedRequests (if accepted then ["/types.xsd"] else []) (fun _ -> xmlResponse personSchema) (fun http ->
            checkHost accepted "Invalid HTTP host" (fun () ->
                Schema.ProducerDescription.Load(http, XDocument.Parse(input), options "", securityServerUri = source) |> ignore))
    let redirectToSchema = function
        | "/service.wsdl" ->
            let response = new HttpResponseMessage(HttpStatusCode.TemporaryRedirect)
            response.Headers.Location <- Uri(target)
            response
        | _ -> xmlResponse personSchema
    let expected = if accepted then [ "/service.wsdl"; "/types.xsd" ] else [ "/service.wsdl" ]
    withRecordedRequests expected redirectToSchema (fun http ->
        checkHost accepted "Invalid HTTP host" (fun () -> http.LoadDocument "XML schema" source |> ignore))

[<Fact>]
let ``Discovery validates the original host before resolving list addresses`` () =
    use forbidden = new Server(fun _ stream -> xml stream clients)
    let alias = $"http://loopback:{forbidden.Uri.Port}/xroad"
    use provider = new XRoadInstanceProvider(config())
    let root = apply provider "LoadXRoadInstance" [| alias; "MEMBER:EE/GOV/123"; false; "" |]
    for group in ["Producers"; "CentralServices"] do
        let error = root |> nested group |> literal "<Note>"
        Assert.Contains("host", error)
    Assert.Empty(forbidden.Requests)

[<Fact>]
let ``A remote WSDL cannot import an XML schema from another port by default`` () =
    use forbidden = new Server(fun _ stream -> xml stream personSchema)
    let remote = forbidden.Uri.AbsoluteUri + "?token=private-token"
    use server = new Server(fun _ stream -> xml stream (description.Replace("types.xsd", remote)))
    let error = descriptionError server.Uri
    Assert.Empty(forbidden.Requests)
    Assert.Contains("xs:import", error.Message)
    Assert.Contains(forbidden.Uri.Authority, error.Message)
    Assert.Contains("AllowedSchemaOrigins", error.Message)
    Assert.DoesNotContain("private-token", error.ToString())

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
let ``An authorized WSDL redirect resolves relative imports at the destination without forwarding cookies`` () =
    use allowed = new Server(fun request stream ->
        match request.Path with
        | "/contracts/service.wsdl" -> xml stream description
        | "/contracts/types.xsd" -> xml stream personSchema
        | _ -> failwith $"Unexpected {request.Path}")
    let target = Uri(allowed.Uri, "/contracts/service.wsdl")
    use server = new Server(fun _ stream ->
        write stream $"HTTP/1.1 302 Found\r\nLocation: {target}\r\nSet-Cookie: token=private-token; Path=/\r\nContent-Length: 0\r\nConnection: close\r\n\r\n")
    use provider = new XRoadServiceProvider(config())
    let origins = allowed.Uri.GetLeftPart(UriPartial.Authority)
    generateFromLocationWithOrigins provider origins server.Uri.AbsoluteUri |> assertPerson
    Assert.Equal(2, allowed.Requests.Length)
    for request in allowed.Requests do
        Assert.DoesNotContain("private-token", String.concat "\n" request.Headers)

[<Fact>]
let ``An allowed XML schema cannot import from an unlisted scheme, host or port`` () =
    use forbidden = new Server(fun _ stream -> xml stream "<unexpected/>")
    let schema = $"""<xs:schema xmlns:xs="http://www.w3.org/2001/XMLSchema" targetNamespace="http://types.x-road.eu/">
        <xs:import namespace="urn:other" schemaLocation="//{forbidden.Uri.Authority}/other.xsd"/>
        <xs:complexType name="Person"/></xs:schema>"""
    use allowed = new Server(fun _ stream -> xml stream schema)
    use server = new Server(wsdlWithSchemaRedirect allowed.Uri)
    use provider = new XRoadServiceProvider(config())
    let origins = $"http://{allowed.Uri.Authority}, https://{forbidden.Uri.Authority}, http://localhost:{forbidden.Uri.Port}"
    let error = Assert.Throws<InvalidOperationException>(fun () ->
        generateFromLocationWithOrigins provider origins server.Uri.AbsoluteUri |> ignore)
    Assert.Single(allowed.Requests) |> ignore
    Assert.Empty(forbidden.Requests)
    Assert.Contains("xs:import", error.Message)
    Assert.Contains(allowed.Uri.Authority, error.Message)
    Assert.Contains(forbidden.Uri.Authority, error.Message)
    Assert.Contains("AllowedSchemaOrigins", error.Message)

[<Fact>]
let ``An authorized schema redirect cannot redirect again to an unlisted port`` () =
    use forbidden = new Server(fun _ stream -> xml stream personSchema)
    use allowed = new Server(fun _ stream -> redirect stream (forbidden.Uri.AbsoluteUri + "?token=private-token"))
    use server = new Server(wsdlWithSchemaRedirect allowed.Uri)
    use provider = new XRoadServiceProvider(config())
    let origins = allowed.Uri.GetLeftPart(UriPartial.Authority)
    let error = Assert.Throws<InvalidOperationException>(fun () ->
        generateFromLocationWithOrigins provider origins server.Uri.AbsoluteUri |> ignore)
    Assert.Single(allowed.Requests) |> ignore
    Assert.Empty(forbidden.Requests)
    Assert.Contains("redirect", error.Message)
    Assert.Contains(forbidden.Uri.Authority, error.Message)
    Assert.DoesNotContain("private-token", error.ToString())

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

[<Theory>]
[<InlineData("getWsdl")>]
[<InlineData("listMethods")>]
let ``A second redirect cannot send a meta service POST to a different port`` (operation: string) =
    use forbidden = new Server(fun _ stream -> xml stream "<unexpected/>")
    use server = new Server(fun request stream ->
        if request.Path = "/xroad" then redirect stream "/next"
        else redirect stream (forbidden.Uri.AbsoluteUri + "?token=private-token"))
    let error = Assert.Throws<InvalidOperationException>(fun () ->
        match operation with
        | "getWsdl" ->
            use provider = new XRoadServiceProvider(config())
            // Permission for schemas does not authorize the POST.
            let origins = forbidden.Uri.GetLeftPart(UriPartial.Authority)
            generateUsingMetaServiceWithOrigins provider origins "" server.Uri |> ignore
        | "listMethods" ->
            use http = new Http.Client()
            http.ListMethods (Http.SecurityServer server.Uri) client producer |> ignore
        | _ -> failwith $"Unexpected operation {operation}")
    Assert.Empty(forbidden.Requests)
    Assert.Equal(2, server.Requests.Length)
    Assert.Equal("POST", server.Requests[1].Method)
    Assert.Equal<byte>(server.Requests[0].Body, server.Requests[1].Body)
    Assert.Contains(operation, error.Message)
    Assert.Contains("redirect", error.Message)
    Assert.DoesNotContain("private-token", error.ToString())

let private withServerKey (cert: X509Certificate2) =
    // Windows TLS needs a private key that Schannel can reopen.
    let pfx = cert.Export(X509ContentType.Pfx)
#if NETFRAMEWORK
    new X509Certificate2(pfx)
#else
    X509CertificateLoader.LoadPkcs12(pfx, null)
#endif

let private issueCertificate issue =
    use key = RSA.Create()
    key.KeySize <- 2048
    let request = CertificateRequest("CN=localhost", key, HashAlgorithmName.SHA256, RSASignaturePadding.Pkcs1)
    use cert = issue request key DateTimeOffset.UtcNow
    withServerKey cert

let private addNames (request: CertificateRequest) =
    let names = SubjectAlternativeNameBuilder()
    names.AddIpAddress(IPAddress.Loopback)
    names.AddDnsName("localhost")
    request.CertificateExtensions.Add(names.Build())

let private certificate () =
    issueCertificate (fun request _ now ->
        addNames request
        request.CreateSelfSigned(now.AddDays(-1.), now.AddDays(1.)))

let private fingerprint (cert: X509Certificate2) =
    use hash = SHA256.Create()
    hash.ComputeHash(cert.Export(X509ContentType.Cert)) |> Array.map (sprintf "%02X") |> String.concat ""

let private withColons digest = digest |> Seq.chunkBySize 2 |> Seq.map String |> String.concat ":"

let private checkDiscoveryRejection provider value address =
    let root = instanceWithCertificate provider value address
    for group, operation in ["Producers", "listClients"; "CentralServices", "listCentralServices"] do
        root |> nested group |> literal "<Note>" |> checkDiagnostic operation "TLS certificate"

let private rejectConfiguration (address: Uri) value reason =
    use discovery = new XRoadInstanceProvider(config())
    use services = new XRoadServiceProvider(config())
    let reject action =
        let error = Assert.Throws<InvalidOperationException>(Action action)
        checkDiagnostic "TrustedServerCertificateSha256" reason (error.ToString())
    reject (fun () -> instanceWithCertificate discovery value address |> ignore)
    reject (fun () -> generateFromLocationWithCertificate services value "" address.AbsoluteUri |> ignore)
    reject (fun () -> generateForServiceWithCertificate services value lookup "" "" address |> ignore)

[<Fact>]
let ``A malformed fingerprint stops every provider before it sends a request`` () =
    use cert = certificate ()
    use server = new Server((fun _ stream -> xml stream clients), cert)
    let digest = fingerprint cert
    let pairs = withColons digest
    for value in [ " "; "private-token"; digest.Substring(1); digest + "0"; " " + digest
                   digest + "\n"; digest + "," + digest; "g" + digest.Substring(1); "０" + digest.Substring(1)
                   pairs + ":"; ":" + pairs; pairs.Remove(2, 1); pairs.Replace(":", "::"); digest.Insert(1, ":") ] do
        rejectConfiguration server.Uri value "64 hexadecimal digits"
    Assert.Empty(server.Requests)

[<Fact>]
let ``A certificate exception requires an HTTPS source even with an authorized schema origin`` () =
    use server = new Server(fun _ stream -> xml stream clients)
    let value = String.replicate 64 "a"
    rejectConfiguration server.Uri value "HTTPS"
    withLocalFiles ["service.wsdl", description] (fun provider ->
        let error = Assert.Throws<InvalidOperationException>(fun () ->
            generateFromLocationWithCertificate provider value "https://schemas.example.org" "service.wsdl" |> ignore)
        checkDiagnostic "TrustedServerCertificateSha256" "HTTPS" (error.ToString()))
    Assert.Empty(server.Requests)

[<Fact>]
let ``Discovery isolates both cached lists and delayed meta service calls by certificate`` () =
    use cert = certificate ()
    use server = new Server((fun request stream ->
        match request.Path with
        | "/listClients?xRoadInstance=EE" -> xml stream clients
        | "/listCentralServices?xRoadInstance=EE" -> xml stream central
        | "/xroad" -> xml stream methods
        | _ -> failwith $"Unexpected {request.Path}"), cert)
    use provider = new XRoadInstanceProvider(config())
    let digest = fingerprint cert
    let explore value =
        let root = instanceWithCertificate provider value server.Uri
        root |> nested "CentralServices" |> nested "lookupPerson" |> ignore
        root |> nested "Producers" |> nested "GOV" |> nested "Agency (456)"
             |> nested "Subsystems" |> nested "registry" |> nested "Services"
    let services = explore digest
    for value in [""; String.replicate 64 "0"] do
        checkDiscoveryRejection provider value server.Uri
    explore (withColons (digest.ToLowerInvariant())) |> ignore
    services |> nested "lookup/v1" |> ignore
    Assert.Equal<string>([ "GET"; "GET"; "POST" ], server.Requests |> Array.map _.Method)

[<Fact>]
let ``A known self-signed certificate permits the WSDL and its schemas only for that trust policy`` () =
    use cert = certificate ()
    use server = new Server((fun request stream ->
        match request.Path with
        | "/xroad" -> xml stream description
        | "/types.xsd" -> xml stream (schemaIncluding "person.xsd")
        | "/person.xsd" -> xml stream personSchema
        | _ -> failwith $"Unexpected {request.Path}"), cert)
    use provider = new XRoadServiceProvider(config())
    let generate value = generateFromLocationWithCertificate provider value "" server.Uri.AbsoluteUri |> assertPerson
    let digest = fingerprint cert
    generate (digest.ToLowerInvariant())
    generate (withColons digest)
    for value in [""; String.replicate 64 "0"] do
        let error = Assert.Throws<HttpRequestException>(fun () -> generate value)
        checkDiagnostic "WSDL" "TLS certificate" (error.ToString())
    Assert.Equal<string>([ "/xroad"; "/types.xsd"; "/person.xsd" ], server.Requests |> Array.map _.Path)

#if !NETFRAMEWORK
[<Fact>]
let ``A platform-trusted replacement certificate works with the original fingerprint`` () =
    Assert.SkipUnless(OperatingSystem.IsLinux(), "This test uses OpenSSL's process-local SSL_CERT_FILE on Linux.")
    use original = certificate ()
    use replacement = certificate ()
    use server = new Server((fun _ stream -> xml stream (wsdlWithSchema personSchema)), replacement)
    let digest = fingerprint original
    use provider = new XRoadServiceProvider(config())
    let error = Assert.Throws<HttpRequestException>(fun () ->
        generateFromLocationWithCertificate provider digest "" server.Uri.AbsoluteUri |> ignore)
    checkDiagnostic "WSDL" "TLS certificate" (error.ToString())
    Assert.Empty(server.Requests)
    // Give only the child compiler platform trust for the replacement certificate.
    let folder = Directory.CreateTempSubdirectory("xroad-trust-")
    try
        let pem = Path.Combine(folder.FullName, "replacement.pem")
        let script = Path.Combine(folder.FullName, "consumer.fsx")
        File.WriteAllText(pem, replacement.ExportCertificatePem())
        File.WriteAllLines(script, [|
            "open FSharp.Data.XRoad"
            $"""type Registry = GenerateTypesUsingServiceDescription<"{server.Uri}", TrustedServerCertificateSha256 = "{digest}">"""
            "let person = Registry.DefinedTypes.EuXRoadTypes.Person()"
        |])
        let start = ProcessStartInfo("dotnet", UseShellExecute = false, RedirectStandardError = true)
        start.Environment["SSL_CERT_FILE"] <- pem
        start.Environment["TMPDIR"] <- folder.FullName
        start.ArgumentList.Add("fsi")
        for reference in [typeof<Optional.Option<int>>; typeof<NodaTime.Instant>; typeof<XRoadServiceProvider>] do
            start.ArgumentList.Add("--reference:" + reference.Assembly.Location)
        start.ArgumentList.Add("--exec")
        start.ArgumentList.Add(script)
        use compiler = Process.Start(start)
        let errors = compiler.StandardError.ReadToEndAsync()
        if not (compiler.WaitForExit(30000)) then
            compiler.Kill(true)
            failwith "Timed out waiting for F# Interactive."
        Assert.True(compiler.ExitCode = 0, errors.GetAwaiter().GetResult())
        Assert.Single(server.Requests) |> ignore
    finally
        folder.Delete(true)
#endif

[<Fact>]
let ``A trusted security server supplies a getWsdl attachment and schema without changing runtime trust`` () =
    use cert = certificate ()
    use server = new Server((fun request stream ->
        match request.Method, request.Path with
        | "POST", "/xroad" -> redirect stream "/getWsdl"
        | "POST", "/getWsdl" ->
            let contentType, body = wsdlResponse description
            respond stream contentType body
        | "GET", "/types.xsd" -> xml stream personSchema
        | _ -> failwith $"Unexpected {request.Method} {request.Path}"), cert)
    use provider = new XRoadServiceProvider(config())
    let generate value =
        generateForServiceWithCertificate provider value lookup "" server.Uri.AbsoluteUri server.Uri |> assertPerson
    generate (fingerprint cert)
    generate (fingerprint cert |> withColons)
    for value in [""; String.replicate 64 "0"] do
        let error = Assert.Throws<HttpRequestException>(fun () -> generate value)
        checkDiagnostic "getWsdl" "TLS certificate" (error.ToString())
    use runtime = new HttpClient(BaseAddress = server.Uri)
    let service = XRoadServiceIdentifier.Parse(lookup)
    Assert.Throws<HttpRequestException>(fun () -> service.GetWsdlAsync(runtime, client).GetAwaiter().GetResult() |> ignore) |> ignore
    Assert.Equal<string>([ "/xroad"; "/getWsdl"; "/types.xsd" ], server.Requests |> Array.map _.Path)
    Assert.Equal<byte>(server.Requests[0].Body, server.Requests[1].Body)
    checkWsdlTarget "registry" "lookup" "v1" (XElement.Parse(Encoding.UTF8.GetString(server.Requests[0].Body)))

let private checkTlsRejection (server: Server) digest =
    let address = Uri(server.Uri, "/private-session/xroad?token=private-token")
    use discovery = new XRoadInstanceProvider(config())
    checkDiscoveryRejection discovery digest address
    use provider = new XRoadServiceProvider(config())
    let error = Assert.Throws<HttpRequestException>(fun () ->
        generateFromLocationWithCertificate provider digest "" address.AbsoluteUri |> ignore)
    checkDiagnostic "WSDL" "TLS certificate" (error.ToString())
    let metaError = Assert.Throws<HttpRequestException>(fun () ->
        generateForServiceWithCertificate provider digest lookup "" "" address |> ignore)
    checkDiagnostic "getWsdl" "TLS certificate" (metaError.ToString())
    Assert.Empty(server.Requests)

let private rejectCertificate (cert: X509Certificate2) =
    use server = new Server((fun _ stream -> xml stream (wsdlWithSchema personSchema)), cert)
    checkTlsRejection server (fingerprint cert)

let private checkSubsequentTlsRejection digest (start: (Request -> Stream -> unit) -> Server) =
    use provider = new XRoadServiceProvider(config())
    use discovery = new XRoadInstanceProvider(config())
    let wsdl = description.Replace("types.xsd", "types.xsd?token=private-token")
    let rejectSchema fromAttachment =
        use source = start (fun request stream ->
            if request.Method = "POST" then
                let contentType, body = wsdlResponse wsdl
                respond stream contentType body
            else xml stream wsdl)
        let error = Assert.Throws<HttpRequestException>(fun () ->
            if fromAttachment then
                generateForServiceWithCertificate provider digest lookup "" source.Uri.AbsoluteUri source.Uri |> ignore
            else generateFromLocationWithCertificate provider digest "" source.Uri.AbsoluteUri |> ignore)
        checkDiagnostic "XML schema" "TLS certificate" (error.ToString())
        Assert.Single(source.Requests) |> ignore
    rejectSchema true
    rejectSchema false
    use list = start (fun _ stream -> xml stream clients)
    let address = Uri(list.Uri, "/private-session/xroad?token=private-token")
    instanceWithCertificate discovery digest address |> nested "Producers" |> nested "GOV" |> nested "Agency (456)"
    |> nested "Services" |> literal "<Note>" |> checkDiagnostic "listMethods" "TLS certificate"
    Assert.Single(list.Requests) |> ignore

#if !NETFRAMEWORK
[<Theory>]
[<InlineData(false)>]
[<InlineData(true)>]
let ``Discovery and generation reject an HTTPS server without a certificate`` (configureTrust: bool) =
    let mutable missing = 0
    let select _ =
        Interlocked.Increment(&missing) |> ignore
        None
    use server = Server.WithCertificateSelection((fun _ _ -> failwith "Unexpected HTTP request"), select)
    checkTlsRejection server (if configureTrust then String.replicate 64 "a" else "")
    Assert.Equal(4, missing)

[<Fact>]
let ``A trusted first request cannot excuse a missing certificate on later downloads`` () =
    use trusted = certificate ()
    let mutable missing = 0
    let select first =
        if first then Some trusted
        else
            Interlocked.Increment(&missing) |> ignore
            None
    checkSubsequentTlsRejection (fingerprint trusted) (fun handle -> Server.WithCertificateSelection(handle, select))
    Assert.Equal(3, missing)
#endif

[<Fact>]
let ``A reissued certificate with the same key cannot use the exception for subsequent downloads`` () =
    use key = RSA.Create()
    key.KeySize <- 2048
    let request = CertificateRequest("CN=localhost", key, HashAlgorithmName.SHA256, RSASignaturePadding.Pkcs1)
    addNames request
    let now = DateTimeOffset.UtcNow
    let issue days =
        use cert = request.CreateSelfSigned(now.AddDays(-1.), now.AddDays(days))
        withServerKey cert
    use trusted = issue 1.
    use cert = issue 2.
    checkSubsequentTlsRejection (fingerprint trusted) (fun handle -> new Server(handle, trusted, cert))

[<Theory>]
[<InlineData("CN=other")>]
[<InlineData("CN=localhost")>]
let ``A matching fingerprint cannot trust another issuer even when its name matches the subject`` (issuer: string) =
    use cert = issueCertificate (fun request key now ->
        addNames request
        use authority = RSA.Create()
        authority.KeySize <- 2048
        let signer = X509SignatureGenerator.CreateForRSA(authority, RSASignaturePadding.Pkcs1)
        use leaf = request.Create(X500DistinguishedName(issuer), signer, now.AddDays(-1.), now.AddDays(1.), [| 1uy |])
        leaf.CopyWithPrivateKey(key))
    rejectCertificate cert

[<Theory>]
[<InlineData("expired")>]
[<InlineData("future")>]
[<InlineData("wrong host")>]
[<InlineData("client authentication only")>]
let ``A matching fingerprint cannot excuse other certificate errors`` (problem: string) =
    use cert = issueCertificate (fun request _ now ->
        if problem = "wrong host" then
            let names = SubjectAlternativeNameBuilder()
            names.AddDnsName("other.example")
            request.CertificateExtensions.Add(names.Build())
        else addNames request
        if problem = "client authentication only" then
            let usage = OidCollection()
            usage.Add(Oid("1.3.6.1.5.5.7.3.2")) |> ignore
            request.CertificateExtensions.Add(X509EnhancedKeyUsageExtension(usage, true))
        let start = if problem = "future" then 1. else -2.
        let finish = if problem = "expired" then -1. else 2.
        request.CreateSelfSigned(now.AddDays(start), now.AddDays(finish)))
    rejectCertificate cert

[<Fact>]
let ``Discovery, WSDL, XML schemas and getWsdl reject an untrusted HTTPS server`` () =
    use cert = certificate ()
    use server = new Server((fun _ stream -> xml stream clients), cert)
    use http = new Http.Client()
    let rejected operation call =
        let error = Assert.Throws<HttpRequestException>(Action call)
        Assert.Contains(operation, error.Message)
        Assert.Contains("TLS certificate", error.Message)
    let securityServer = Http.SecurityServer server.Uri
    rejected "listClients" (fun () -> http.ListClients securityServer "EE" false |> ignore)
    rejected "listCentralServices" (fun () -> http.ListCentralServices securityServer "EE" false |> ignore)
    rejected "listMethods" (fun () -> http.ListMethods securityServer client producer |> ignore)
    rejected "WSDL" (fun () -> Schema.ProducerDescription.Load(http, server.Uri, options "") |> ignore)
    use provider = new XRoadServiceProvider(config())
    use wsdl = new Server(wsdlWithSchemaRedirect server.Uri)
    let origins = server.Uri.GetLeftPart(UriPartial.Authority)
    rejected "XML schema" (fun () -> generateFromLocationWithOrigins provider origins wsdl.Uri.AbsoluteUri |> ignore)
    rejected "getWsdl" (fun () -> generateUsingMetaService provider "" server.Uri |> ignore)
    Assert.Empty(server.Requests)

[<Theory>]
[<InlineData(false, false)>]
[<InlineData(false, true)>]
[<InlineData(true, false)>]
[<InlineData(true, true)>]
let ``An authorized schema origin cannot inherit the certificate exception of a WSDL or getWsdl attachment`` (viaRedirect: bool, differentHost: bool) =
    use cert = certificate ()
    use other = new Server((fun request stream ->
        if request.Path = "/control" then xml stream (wsdlWithSchema personSchema)
        else xml stream personSchema), cert)
    // Both names match the certificate. Change only the host or only the port.
    let destination (uri: Uri) =
        if differentHost then Uri($"https://localhost:{uri.Port}/forbidden") else other.Uri
    let serve (request: Request) stream =
        let authority = request.Headers |> List.find (fun h -> h.StartsWith("Host:", StringComparison.OrdinalIgnoreCase))
        let target = destination (Uri("https://" + authority.Substring(5).Trim()))
        let wsdl = if viaRedirect then description else description.Replace("types.xsd", target.AbsoluteUri)
        match request.Method, request.Path with
        | "POST", "/xroad" ->
            let contentType, body = wsdlResponse wsdl
            respond stream contentType body
        | "GET", "/xroad" -> xml stream wsdl
        | "GET", "/types.xsd" -> redirect stream target.AbsoluteUri
        | "GET", "/control" -> xml stream (wsdlWithSchema personSchema)
        | _ -> xml stream personSchema
    use server = new Server(serve, cert)
    use provider = new XRoadServiceProvider(config())
    let origins = (destination server.Uri).GetLeftPart(UriPartial.Authority)
    let digest = fingerprint cert
    let reject call =
        let error = Assert.Throws<HttpRequestException>(Action call)
        checkDiagnostic "XML schema" "TLS certificate" (error.ToString())
        Assert.Contains(origins, error.Message)
    reject (fun () -> generateFromLocationWithCertificate provider digest origins server.Uri.AbsoluteUri |> ignore)
    reject (fun () -> generateForServiceWithCertificate provider digest lookup origins server.Uri.AbsoluteUri server.Uri |> ignore)
    Assert.Equal((if viaRedirect then 4 else 2), server.Requests.Length)
    Assert.Empty(other.Requests)
    generateFromLocationWithCertificate provider digest "" (origins + "/control") |> assertPerson

[<Fact>]
let ``An HTTPS download refuses a downgrade before contacting the HTTP server`` () =
    use forbidden = new Server(fun _ stream -> xml stream clients)
    use cert = certificate ()
    use server = new Server((fun request stream ->
        match request.Path with
        | "/xroad" -> xml stream clients
        | "/service.wsdl" -> xml stream (description.Replace("types.xsd", forbidden.Uri.AbsoluteUri))
        | "/redirect.wsdl" -> xml stream description
        | _ -> redirect stream forbidden.Uri.AbsoluteUri), cert)
    use provider = new XRoadServiceProvider(config())
    use discovery = new XRoadInstanceProvider(config())
    let digest = fingerprint cert
    instanceWithCertificate discovery digest server.Uri |> nested "Producers" |> literal "<Note>"
    |> checkDiagnostic "listClients" "downgrade"
    let origins = forbidden.Uri.GetLeftPart(UriPartial.Authority)
    for path in ["service.wsdl"; "redirect.wsdl"] do
        let schemaError = Assert.Throws<InvalidOperationException>(fun () ->
            generateFromLocationWithCertificate provider digest origins (Uri(server.Uri, path).AbsoluteUri) |> ignore)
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

[<Theory>]
[<InlineData("")>]
[<InlineData("./")>]
[<InlineData("schemas/../")>]
let ``SchemaBaseUri locates an XML schema beside a local copy of the getWsdl attachment`` (prefix: string) =
    withPersonSchema (fun provider path ->
        let baseUri = Uri(Uri(path), "service.wsdl").AbsoluteUri
        for _, input in schemaReferences (prefix + Path.GetFileName(path)) do
            let root, _ = replyWithWsdl input (generateUsingMetaService provider baseUri)
            assertPerson root)

[<Theory>]
[<InlineData("#0")>]
[<InlineData("?revision=2")>]
let ``A relative fragment or query in a getWsdl attachment uses the file specified by SchemaBaseUri`` (location: string) =
    withPersonSchema (fun provider path ->
        let generate = generateUsingMetaService provider (Uri(path).AbsoluteUri)
        for _, input in schemaReferences location do
            let root, _ = replyWithWsdl input generate
            assertPerson root)

let private checkBlockedFile generate location =
    for kind, input in schemaReferences location do
        let error = Assert.Throws<InvalidOperationException>(fun () -> replyWithWsdl input generate |> ignore)
        checkDiagnostic "getWsdl" kind error.Message
        Assert.Contains("cannot select a local file", error.Message)
        Assert.DoesNotContain(location, error.ToString())

[<Fact>]
let ``A local SchemaBaseUri cannot authorize an absolute file in a getWsdl attachment`` () =
    withPersonSchema (fun provider path ->
        let baseUri = Uri(Uri(path), "service.wsdl").AbsoluteUri
        let generate = generateUsingMetaService provider baseUri
        for location in [Uri(path).AbsoluteUri; path] do
            checkBlockedFile generate location)

[<Theory>]
[<InlineData("file:/schemas/types.xsd")>]
[<InlineData("/schemas/types.xsd")>]
[<InlineData(@"\schemas\types.xsd")>]
[<InlineData("D:/schemas/types.xsd")>]
[<InlineData(@"D:\schemas\types.xsd")>]
[<InlineData("D|/schemas/types.xsd")>]
[<InlineData(@"D|\schemas\types.xsd")>]
let ``A Windows SchemaBaseUri cannot authorize a drive-rooted file reference`` (location: string) =
    use provider = new XRoadServiceProvider(config())
    let generate = generateUsingMetaService provider "file:///C:/project/service.wsdl"
    checkBlockedFile generate location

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
        Schema.ProducerDescription.Load(http, document, options "", securityServerUri = Uri("https://server.test/xroad")) |> ignore)
    Assert.Contains("downgrade", error.Message)
    Assert.Contains("getWsdl", error.Message)
    Assert.Contains("import", error.Message)
    Assert.Contains(forbidden.Uri.Authority, error.Message)
    Assert.Empty(forbidden.Requests)

[<Fact>]
let ``A local SchemaBaseUri cannot hide an HTTPS downgrade from a getWsdl attachment`` () =
    use forbidden = new Server(fun _ stream -> xml stream personSchema)
    let origins = forbidden.Uri.GetLeftPart(UriPartial.Authority)
    use http = new Http.Client()
    withPersonSchema (fun _ path ->
        File.WriteAllText(path, schemaIncluding forbidden.Uri.AbsoluteUri)
        let wsdl = XDocument.Parse(description.Replace("types.xsd", Path.GetFileName(path)))
        let error = Assert.Throws<InvalidOperationException>(fun () ->
            Schema.ProducerDescription.Load(http, wsdl, options origins, securityServerUri = Uri("https://server.test/xroad"),
                                            schemaBaseUri = Uri(path)) |> ignore)
        Assert.Contains("downgrade", error.Message)
        Assert.Contains("xs:include", error.Message))
    Assert.Empty(forbidden.Requests)

[<Fact>]
let ``Base64 overhead does not prevent generation from a large getWsdl attachment`` () =
    // The WSDL fits in 25 MiB, but its multipart response exceeds 32 MiB.
    let wsdl = wsdlWithSchema personSchema
    use provider = new XRoadServiceProvider(config())
    let root, _ = replyWithWsdl (wsdl.PadRight(25 * 1024 * 1024)) (generateUsingMetaService provider "")
    assertPerson root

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
let ``The provider deadline covers a stalled getWsdl attachment after a redirect`` () =
    use closed = new ManualResetEventSlim()
    use server = new Server(fun request stream ->
        if request.Path = "/xroad" then redirect stream "/getWsdl"
        else
            write stream "HTTP/1.1 200 OK\r\nContent-Type: multipart/related; boundary=parts\r\nContent-Length: 500\r\n\r\n--parts\r\n"
            waitForDisconnect stream
            closed.Set())
    use http = new Http.Client(timeout = TimeSpan.FromMilliseconds(750.))
    let error = Assert.Throws<TimeoutException>(fun () ->
        http.GetWsdl (Http.SecurityServer server.Uri) client (XRoadServiceIdentifier.Parse lookup) |> ignore)
    checkDiagnostic "getWsdl" "timed out" (error.ToString())
    Assert.True(closed.Wait(3500))
    Assert.Equal(2, server.Requests.Length)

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

let private documentDiagnostic address =
    let error = descriptionError address
    assertRedacted (error.ToString())
    error.Message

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
    use services = new XRoadServiceProvider(config())
    let metaError = Assert.Throws<InvalidOperationException>(fun () ->
        generateUsingMetaService services "" address |> ignore)
    checkDiagnostic "getWsdl" "credentials" (metaError.ToString())
    for location in [address.AbsoluteUri; $"//{address.UserInfo}@{address.Authority}/types.xsd"] do
        use wsdl = new Server(fun _ stream -> xml stream (description.Replace("types.xsd", location)))
        let allowed = forbidden.Uri.GetLeftPart(UriPartial.Authority)
        let error = Assert.Throws<InvalidOperationException>(fun () ->
            generateFromLocationWithOrigins services allowed wsdl.Uri.AbsoluteUri |> ignore)
        checkDiagnostic "XML schema" "credentials" (error.ToString())
    Assert.Empty(forbidden.Requests)

let providerDownloads =
    TheoryData<string>("listClients", "listCentralServices", "listMethods", "getWsdl", "WSDL", "XML schema")

let private checkDownloadFailure operation (reason: string) reply =
    let path = "/private-session/xroad?token=private-token"
    let discover select (address: Uri) =
        use provider = new XRoadInstanceProvider(config())
        // Discovery GETs replace the original query with the X-Road instance.
        apply provider "LoadXRoadInstance" [| address.AbsoluteUri; "SUBSYSTEM:private-token/GOV/123/client"; false; "" |]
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
        | "getWsdl" ->
            direct, fun address ->
                use provider = new XRoadServiceProvider(config())
                let error = Assert.ThrowsAny<Exception>(fun () -> generateUsingMetaService provider "" address |> ignore)
                assertRedacted (error.ToString())
                error.Message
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

let serviceIdentifiers = SoapServer.serviceIdentifiers

[<Theory>]
[<MemberData(nameof serviceIdentifiers)>]
let ``Generation selects the requested producer and service version`` (value: string, subsystem: string, code: string, version: string) =
    use provider = new XRoadServiceProvider(config())
    let _, sent = replyWithWsdl (wsdlWithSchema personSchema) (generateForService provider value "" "")
    checkWsdlTarget subsystem code version (XElement.Parse(Encoding.UTF8.GetString(sent)))

[<Theory>]
[<InlineData("getWsdl")>]
[<InlineData("listMethods")>]
let ``Malformed MIME fields identify the operation without disclosing header values`` (operation: string) =
    let valid = [ "Content-ID: <root>"; ""; methods ]
    let outer = """multipart/related; start="<root> (private-unfinished"; boundary=parts"""
    checkDownloadFailure operation "Invalid content ID" (fun stream -> respond stream outer (multipartBody [valid]))
    for id in emptyContentIds do
        let contentType, body = invalidStartParameter id
        checkDownloadFailure operation "Invalid content ID" (fun stream -> respond stream contentType body)
    let multipart = "multipart/related; boundary=parts"
    let duplicate = "; private-token=a; private-token=b"
    let check contentType body =
        checkDownloadFailure operation "Invalid content type" (fun stream -> respond stream contentType body)
    for header in [ "text/"; "(private-comment)"; multipart + duplicate ] do
        check header (multipartBody [valid])

[<Theory>]
[<MemberData(nameof providerDownloads)>]
let ``Provider downloads reject multiple HTTP Content-Type headers`` operation =
    checkDownloadFailure operation "Invalid content type" (fun stream ->
        respond stream "text/xml\r\nContent-Type: application/private-type" (Encoding.UTF8.GetBytes("<private-body/>")))

[<Fact>]
let ``Discovery rejects malformed MIME content types on the SOAP part even with a BOM`` () =
    for header, prefix in invalidContentTypesWithPrefixes do
        let body = multipartBody [[ $"Content-Type: {header}"; "Content-ID: <root>"; ""; prefix + methods ]]
        checkDownloadFailure "listMethods" "Invalid content type" (fun stream -> respond stream "multipart/related; boundary=parts" body)

[<Fact>]
let ``Discovery rejects duplicate MIME headers on the SOAP part`` () =
    for fields in duplicatePartHeaders do
        let body = multipartBody [fields @ [ ""; methods ]]
        checkDownloadFailure "listMethods" "Duplicate MIME header" (fun stream -> respond stream "multipart/related; boundary=parts" body)

let invalidWsdlHeaders = SoapServer.invalidWsdlHeaders

[<Theory>]
[<MemberData(nameof invalidWsdlHeaders)>]
let ``Generation rejects malformed attachment headers even with a BOM`` (_header: string, contentType: string, body: byte[]) =
    checkDownloadFailure "getWsdl" "Invalid content type" (fun stream -> respond stream contentType body)

[<Fact>]
let ``Discovery rejects attachments that lack a content ID`` () =
    let check header reason =
        let body = multipartBody [[ "Content-ID: <root>"; ""; methods ]; [header; ""; "<private-body/>" ]]
        checkDownloadFailure "listMethods" reason (fun stream -> respond stream "multipart/related; boundary=parts" body)
    check "Content-Type: text/xml" "Invalid multipart response"
    for id in emptyContentIds do check $"Content-ID: {id}" "Invalid content ID"

let encodedWsdlResponses = SoapServer.encodedWsdlResponses

[<Theory>]
[<MemberData(nameof encodedWsdlResponses)>]
let ``Generation preserves type names in encoded getWsdl attachments`` (_encoding: string, contentType: string, body: byte[], _expected: string) =
    use provider = new XRoadServiceProvider(config())
    let root, _ = reply contentType body (generateUsingMetaService provider "")
    root |> nested "DefinedTypes" |> nested "EuXRoadTypes" |> nested "Tõnu" |> ignore

let invalidWsdlEncodings = SoapServer.invalidWsdlEncodings

[<Theory>]
[<MemberData(nameof invalidWsdlEncodings)>]
let ``Invalid getWsdl attachment encodings stop generation without disclosing the response`` (_reason: string, contentType: string, body: byte[]) =
    checkDownloadFailure "getWsdl" "character encoding" (fun stream -> respond stream contentType body)

[<Fact>]
let ``Invalid bytes in the getWsdl SOAP envelope stop generation`` () =
    let contentType, body = SoapServer.invalidSoapEncoding
    checkDownloadFailure "getWsdl" "Invalid getWsdl SOAP response" (fun stream -> respond stream contentType body)

[<Fact>]
let ``An absent getWsdl attachment stops generation`` () =
    let contentType, body = SoapServer.missingWsdl
    checkDownloadFailure "getWsdl" "Missing getWsdl attachment" (fun stream -> respond stream contentType body)

let malformedWsdlResponses = SoapServer.malformedWsdlResponses

[<Theory>]
[<MemberData(nameof malformedWsdlResponses)>]
let ``Malformed getWsdl responses stop generation without disclosing the response`` (_reason: string, contentType: string, body: byte[]) =
    checkMalformedResponse (fun () ->
        checkDownloadFailure "getWsdl" "Invalid getWsdl SOAP response" (fun stream -> respond stream contentType body))

[<Theory>]
[<MemberData(nameof providerDownloads)>]
let ``An oversized XML response fails before the editor buffers its contents`` operation =
    checkMalformedResponse (fun () -> checkDownloadFailure operation "size limit" oversizedXml)

let private chunked contentType (chunks: byte[] seq) stream =
    write stream $"HTTP/1.1 200 OK\r\nContent-Type: {contentType}\r\nTransfer-Encoding: chunked\r\nConnection: close\r\n\r\n"
    for chunk in chunks do
        write stream $"{chunk.Length:X}\r\n"
        stream.Write(chunk, 0, chunk.Length)
        write stream "\r\n"
    write stream "0\r\n\r\n"

[<Theory>]
[<MemberData(nameof providerDownloads)>]
let ``An oversized chunked response reports the XML size limit`` (operation: string) =
    let chunks = Seq.replicate 512 (Array.zeroCreate<byte> 65536)
    for header in ["text/xml"; "text/xml\r\nContent-Length: 1"] do
        checkDownloadFailure operation "size limit" (chunked header (Seq.append chunks [[| 1uy |]]))

[<Fact>]
let ``Chunked meta service responses preserve the SOAP envelope and WSDL attachment`` () =
    let contentType, body = wsdlResponse (wsdlWithSchema personSchema)
    use server = new Server(fun request stream ->
        match request.Method, request.Path with
        | "GET", "/listClients?xRoadInstance=EE" -> chunked "text/xml" [Encoding.UTF8.GetBytes(clients)] stream
        | "GET", "/listCentralServices?xRoadInstance=EE" -> chunked "text/xml" [Encoding.UTF8.GetBytes(central)] stream
        | "GET", "/xroad" -> chunked "text/xml" [Encoding.UTF8.GetBytes(description)] stream
        | "GET", "/types.xsd" -> chunked "text/xml" [Encoding.UTF8.GetBytes(personSchema)] stream
        | "POST", "/xroad" -> chunked "text/xml" [Encoding.UTF8.GetBytes(methods)] stream
        | "POST", "/getWsdl" -> chunked contentType [body] stream
        | _ -> failwith $"Unexpected {request.Method} {request.Path}")
    use discovery = new XRoadInstanceProvider(config())
    let root = instance discovery server.Uri
    root |> nested "CentralServices" |> nested "lookupPerson" |> ignore
    root |> nested "Producers" |> nested "GOV" |> nested "Agency (456)"
    |> nested "Services" |> nested "lookup/v1" |> ignore
    use provider = new XRoadServiceProvider(config())
    generatePerson provider server.Uri.AbsoluteUri
    generateUsingMetaService provider "" (Uri(server.Uri, "/getWsdl")) |> assertPerson
    checkDownloadFailure "getWsdl" "Missing getWsdl attachment" (chunked "text/xml" [Encoding.UTF8.GetBytes(List.last wsdlRoot)])

[<Theory>]
[<MemberData(nameof providerDownloads)>]
let ``HTTP failures report the status without the request path, query, reason phrase or body`` operation =
    checkDownloadFailure operation "403" (fun stream ->
        write stream "HTTP/1.1 403 private-reason\r\nContent-Length: 12\r\nConnection: close\r\n\r\nprivate-body")

[<Theory>]
[<MemberData(nameof providerDownloads)>]
let ``Malformed XML diagnostics omit the response content`` operation =
    checkMalformedResponse (fun () ->
        checkDownloadFailure operation "invalid XML" (fun stream -> xml stream "<private-data></other>"))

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

[<Theory>]
[<MemberData(nameof sensitiveReferences)>]
[<InlineData("")>]
[<InlineData("  ")>]
[<InlineData("*.example.org")>]
[<InlineData("ftp://example.org")>]
[<InlineData("https://*.example.org")>]
[<InlineData("https://example.org/")>]
[<InlineData("https://example.org:")>]
[<InlineData("https://example.org:0")>]
[<InlineData("https://example.org:65536")>]
[<InlineData("https://example.org/private-path/..")>]
[<InlineData("https://example.org?private-token")>]
[<InlineData("https://example.org#private-fragment")>]
[<InlineData("https://private-user@example.org")>]
[<InlineData("https://@example.org")>]
let ``A malformed AllowedSchemaOrigins entry stops generation before any download`` (entry: string) =
    use forbidden = new Server(fun _ stream -> xml stream description)
    use provider = new XRoadServiceProvider(config())
    checkOriginEntry false entry provider forbidden.Uri
    Assert.Empty(forbidden.Requests)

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
