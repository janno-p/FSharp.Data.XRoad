module FSharp.Data.XRoadImplementation

open System
open System.Collections.Concurrent
open System.Net.Http
open System.Reflection
open System.Runtime.CompilerServices
open System.Threading
open System.Threading.Tasks
open System.Xml.Linq
open FSharp.Core.CompilerServices
open FSharp.Data.XRoad
open FSharp.Data.XRoad.Schema
open ProviderImplementation.ProvidedTypes

[<AutoOpen>]
module internal Helpers =
    let (|DiscoveryArguments|) (args: obj array) =
        match args with
        | [| server; client; refresh; fingerprint |] ->
            unbox<string> server, unbox<string> client, unbox<bool> refresh, unbox<string> fingerprint
        | _ -> failwith "never"

    let parseOperationFilters : string -> string list = function
        | null -> []
        | value -> value.Split([| ',' |], StringSplitOptions.RemoveEmptyEntries) |> Array.map (fun x -> x.Trim()) |> Array.toList

    let options languageCode filter origins certificate =
        { LanguageCode = languageCode
          OperationFilter = parseOperationFilters filter
          AllowedSchemaOrigins = Http.parseSchemaOrigins origins
          TrustedCertificate = certificate }

    // All service generators append ForceRefresh after their string parameters.
    let generationArguments (args: obj array) =
        args[..args.Length - 2] |> Array.map unbox<string>, unbox<bool> (Array.last args)

    let (|WsdlArguments|) args =
        match generationArguments args with
        | [| input; language; filter; origins |], refresh -> input, options language filter origins None, refresh
        | _ -> failwith "never"

    let (|MetaServiceArguments|) args =
        match generationArguments args with
        | [| address; client; service; language; filter; baseUri; origins; fingerprint |], refresh ->
            let server = Http.SecurityServer(Uri(address), fingerprint)
            server, client, service, baseUri, options language filter origins server.Certificate, refresh
        | _ -> failwith "never"

    let toStaticParams def =
        def |> List.map (fun (parameter: ProvidedStaticParameter, doc) -> parameter.AddXmlDoc(doc); parameter)

    let trustedCertificateParameter () =
        ProvidedStaticParameter("TrustedServerCertificateSha256", typeof<string>, ""),
        "SHA-256 fingerprint of the complete self-signed certificate for this HTTPS host and port. Use 64 hexadecimal digits, optionally in pairs separated by colons."

    let createHttpClient (provider: TypeProviderForNamespaces) =
        let http = new Http.Client()
        provider.Disposing.Add(fun _ -> (http :> IDisposable).Dispose())
        http

[<TypeProvider>]
type XRoadInstanceProvider (config: TypeProviderConfig) as this =
    inherit TypeProviderForNamespaces (config, assemblyReplacementMap=[("FSharp.Data.XRoad.DesignTime", "FSharp.Data.XRoad")], addDefaultProbingLocation=true)

    let ns = "FSharp.Data.XRoad"
    let asm = Assembly.GetExecutingAssembly()
    let http = createHttpClient this

    // check we contain a copy of runtime files, and are not referencing the runtime DLL
    do assert (typeof<XRoadMemberIdentifier>.Assembly.GetName().Name = asm.GetName().Name)

    let createNoteField message : MemberInfo =
        let field = ProvidedField.Literal("<Note>", typeof<string>, message)
        field.AddXmlDoc(message)
        upcast field

    let addDiscovery (parent: ProvidedTypeDefinition) discover =
        parent.AddMembersDelayed(fun () ->
            try discover ()
            with e -> [createNoteField e.Message])

    let createServiceTy (clientId: XRoadMemberIdentifier) (serviceId: XRoadServiceIdentifier) =
        let versionSuffix = serviceId.ServiceVersion |> strToOption |> Option.map (sprintf "/%s") |> Option.defaultValue ""
        let serviceName = sprintf "%s%s" serviceId.ServiceCode versionSuffix
        let serviceTy = ProvidedTypeDefinition(serviceName, Some typeof<obj>, hideObjectMethods=true)
        serviceTy.AddMembersDelayed (fun _ -> [
            let c1, c2, c3, c4 = (clientId.XRoadInstance, clientId.MemberClass, clientId.MemberCode, clientId.SubsystemCode)
            let s1, s2, s3, s4, s5, s6 = (serviceId.Owner.XRoadInstance, serviceId.Owner.MemberClass, serviceId.Owner.MemberCode, serviceId.Owner.SubsystemCode, serviceId.ServiceCode, serviceId.ServiceVersion)

            let client = <@@ XRoadMemberIdentifier(c1, c2, c3, c4) @@>
            let service = <@@ XRoadServiceIdentifier(XRoadMemberIdentifier(s1, s2, s3, s4), s5, s6) @@>
            yield ProvidedProperty("Identifier", typeof<XRoadServiceIdentifier>, isStatic=true, getterCode=(fun _ -> service)) :> MemberInfo

            for withDestination in [false; true] do
                let parameters = [
                    ProvidedParameter("httpClient", typeof<HttpClient>)
                    if withDestination then ProvidedParameter("destination", typeof<Uri>)
                    ProvidedParameter("cancellationToken", typeof<CancellationToken>, optionalValue = null)
                ]
                let invoke = function
                    | [http; token] ->
                        <@@ (%%service: XRoadServiceIdentifier).GetWsdlAsync(%%http, %%client, (%%token: CancellationToken)) @@>
                    | [http; destination; token] ->
                        <@@ (%%service: XRoadServiceIdentifier).GetWsdlAsync(%%http, %%client, %%destination, %%token) @@>
                    | _ -> invalidArg "args" "Unexpected GetWsdlAsync arguments."
                yield ProvidedMethod("GetWsdlAsync", parameters, typeof<Task<string>>, isStatic=true, invokeCode=invoke) :> MemberInfo

            yield ProvidedField.Literal("IdentifierString", typeof<string>, serviceId.ToString()) :> MemberInfo
            yield ProvidedField.Literal("ServiceCode", typeof<string>, serviceId.ServiceCode) :> MemberInfo

            match serviceId.ServiceVersion |> strToOption with
            | Some(versionValue) ->
                yield ProvidedField.Literal("ServiceVersion", typeof<string>, versionValue) :> MemberInfo
            | None -> ()
        ])
        serviceTy

    let createServicesType listMethods clientId (ownerId: XRoadMemberIdentifier) =
        let servicesTy = ProvidedTypeDefinition("Services", Some typeof<obj>, hideObjectMethods=true)
        servicesTy.AddXmlDoc($"Services defined for {ownerId}.")
        addDiscovery servicesTy (fun () ->
            listMethods ownerId
            |> List.map (fun serviceId -> createServiceTy clientId serviceId :> MemberInfo))
        servicesTy

    let createXRoadSubsystemType listMethods clientId (subsystemId: XRoadMemberIdentifier) =
        let xRoadInstance, memberClass, memberCode, subsystemCode = (subsystemId.XRoadInstance, subsystemId.MemberClass, subsystemId.MemberCode, subsystemId.SubsystemCode)
        let subsystemTy = ProvidedTypeDefinition(subsystemCode, Some typeof<obj>, hideObjectMethods=true)
        subsystemTy.AddXmlDoc (sprintf "Subsystem %s." subsystemCode)
        subsystemTy.AddMembersDelayed(fun _ -> [
            yield ProvidedField.Literal("Name", typeof<string>, subsystemCode) :> MemberInfo
            yield ProvidedProperty("Identifier", typeof<XRoadMemberIdentifier>, isStatic=true, getterCode=(fun _ -> <@@ XRoadMemberIdentifier(xRoadInstance, memberClass, memberCode, subsystemCode) @@>)) :> MemberInfo
            yield ProvidedField.Literal("IdentifierString", typeof<string>, subsystemId.ToString()) :> MemberInfo

            yield createServicesType listMethods clientId subsystemId :> MemberInfo
        ])
        subsystemTy

    let createXRoadMemberType listMethods clientId xRoadInstance xRoadMemberClassName (xRoadMember: Http.XRoadMember) =
        let xRoadMemberCode = xRoadMember.Code
        let xRoadMemberId = XRoadMemberIdentifier(xRoadInstance, xRoadMemberClassName, xRoadMember.Code)
        let xRoadMemberTy = ProvidedTypeDefinition(sprintf "%s (%s)" xRoadMember.Name xRoadMember.Code, Some typeof<obj>, hideObjectMethods=true)
        xRoadMemberTy.AddXmlDoc(xRoadMember.Name)
        xRoadMemberTy.AddMembersDelayed(fun _ -> [
            yield ProvidedField.Literal("Name", typeof<string>, xRoadMember.Name) :> MemberInfo
            yield ProvidedField.Literal("Code", typeof<string>, xRoadMember.Code) :> MemberInfo
            yield ProvidedProperty("Identifier", typeof<XRoadMemberIdentifier>, isStatic=true, getterCode=(fun _ -> <@@ XRoadMemberIdentifier(xRoadInstance, xRoadMemberClassName, xRoadMemberCode) @@>)) :> MemberInfo
            yield ProvidedField.Literal("IdentifierString", typeof<string>, XRoadMemberIdentifier(xRoadInstance, xRoadMemberClassName, xRoadMemberCode).ToString()) :> MemberInfo

            yield createServicesType listMethods clientId xRoadMemberId :> MemberInfo

            match xRoadMember.Subsystems with
            | [] -> ()
            | subsystems ->
                let subsystemsTy = ProvidedTypeDefinition("Subsystems", Some typeof<obj>, hideObjectMethods=true)
                subsystemsTy.AddXmlDoc(sprintf "Subsystems defined for X-Road member %s (%s)." xRoadMember.Name xRoadMember.Code)
                subsystemsTy.AddMembersDelayed (fun _ ->
                    subsystems
                    |> List.map (fun subsystem ->
                        let subsystemId = XRoadMemberIdentifier(xRoadMemberId.XRoadInstance, xRoadMemberId.MemberClass, xRoadMemberId.MemberCode, subsystem)
                        createXRoadSubsystemType listMethods clientId subsystemId :> MemberInfo
                    )
                )
                yield subsystemsTy :> MemberInfo
        ])
        xRoadMemberTy

    // Two names for one producer must show the same services even if another
    // generation refreshes or evicts the provider-wide entry between lookups.
    // Only the pending aliases own the key. Disposal releases their snapshots.
    let mutable aliases = ConditionalWeakTable<obj, ConcurrentDictionary<string, XRoadServiceIdentifier list option ref>>()
    do this.Disposing.Add(fun _ -> aliases <- ConditionalWeakTable())

    let shareMethods listMethods =
        let memberKey = obj()
        fun (owner: XRoadMemberIdentifier) ->
            let services = aliases.GetOrCreateValue(memberKey)
            let snapshot = services.GetOrAdd(owner.SubsystemCode, fun _ -> ref None)
            lock snapshot (fun () ->
                match snapshot.Value with
                | Some result -> result
                | None ->
                    let result = listMethods owner
                    snapshot.Value <- Some result
                    result)

    let createXRoadMemberClassType listMethods clientId xRoadInstance (xRoadMemberClass: Http.XRoadMemberClass) =
        let xRoadMemberClassTy = ProvidedTypeDefinition(xRoadMemberClass.Name, Some typeof<obj>, hideObjectMethods=true)
        xRoadMemberClassTy.AddXmlDoc(xRoadMemberClass.Name)
        xRoadMemberClassTy.AddMember(ProvidedField.Literal("Name", typeof<string>, xRoadMemberClass.Name))
        xRoadMemberClassTy.AddMembersDelayed (fun _ ->
            let shared =
                xRoadMemberClass.Members
                |> List.countBy _.Code
                |> List.choose (fun (code, count) -> if count > 1 then Some (code, shareMethods listMethods) else None)
                |> Map.ofList
            xRoadMemberClass.Members |> List.map (fun memberInfo ->
                let lookup = shared.TryFind(memberInfo.Code) |> Option.defaultValue listMethods
                createXRoadMemberType lookup clientId xRoadInstance xRoadMemberClass.Name memberInfo :> MemberInfo)
        )
        xRoadMemberClassTy

    let createProducersType server clientId xRoadInstance forceRefresh =
        let listMethods owner = http.ListMethods server clientId owner forceRefresh
        let producersTy = ProvidedTypeDefinition("Producers", Some typeof<obj>, hideObjectMethods=true)
        producersTy.AddXmlDoc("All available producers in particular v6 X-Road instance.")
        addDiscovery producersTy (fun () ->
            http.ListClients server xRoadInstance forceRefresh
            |> List.map (fun xRoadMemberClass -> createXRoadMemberClassType listMethods clientId xRoadInstance xRoadMemberClass :> MemberInfo))
        producersTy

    let createCentralServicesType server xRoadInstance forceRefresh =
        let centralServicesTy = ProvidedTypeDefinition("CentralServices", Some typeof<obj>, hideObjectMethods=true)
        centralServicesTy.AddXmlDoc("All available central services in particular v6 X-Road instance.")
        addDiscovery centralServicesTy (fun () ->
            match http.ListCentralServices server xRoadInstance forceRefresh with
            | [] -> [createNoteField "No central services are listed in this X-Road instance."]
            | services ->
                services |> List.map (fun serviceCode ->
                    let centralServiceType = ProvidedTypeDefinition(serviceCode, Some typeof<obj>, hideObjectMethods=true)
                    centralServiceType.AddMembersDelayed(fun _ -> [
                        yield ProvidedField.Literal("Name", typeof<string>, serviceCode) :> MemberInfo
                        yield ProvidedProperty("Identifier", typeof<XRoadCentralServiceIdentifier>, isStatic=true, getterCode=(fun _ -> <@@ XRoadCentralServiceIdentifier(xRoadInstance, serviceCode) @@>)) :> MemberInfo
                        yield ProvidedField.Literal("IdentifierString", typeof<obj>, XRoadCentralServiceIdentifier(xRoadInstance, serviceCode).ToString()) :> MemberInfo
                    ])
                    upcast centralServiceType))
        centralServicesTy

    let createServerInstanceType typeName (DiscoveryArguments (securityServerUriString, clientIdentifierString, forceRefresh, fingerprint)) =
        let instanceTy = ProvidedTypeDefinition(asm, ns, typeName, Some typeof<obj>)

        let clientId = XRoadMemberIdentifier.Parse(clientIdentifierString)
        let xRoadInstance = clientId.XRoadInstance
        let memberClass = clientId.MemberClass
        let memberCode = clientId.MemberCode
        let subsystemCode = clientId.SubsystemCode

        let identifier = ProvidedProperty("Identifier", typeof<XRoadMemberIdentifier>, isStatic=true, getterCode=(fun _ -> <@@ XRoadMemberIdentifier(xRoadInstance, memberClass, memberCode, subsystemCode) @@>))
        instanceTy.AddMember(identifier)

        let identifier = ProvidedProperty("Uri", typeof<Uri>, isStatic=true, getterCode=(fun _ -> <@@ Uri(securityServerUriString) @@>))
        instanceTy.AddMember(identifier)

        let identifierString = ProvidedField.Literal("IdentifierString", typeof<string>, clientIdentifierString)
        instanceTy.AddMember(identifierString)

        let uriString = ProvidedField.Literal("UriString", typeof<string>, securityServerUriString)
        instanceTy.AddMember(uriString)

        let instanceField = ProvidedField.Literal("XRoadInstance", typeof<string>, xRoadInstance)
        instanceTy.AddMember(instanceField)

        let memberClassField = ProvidedField.Literal("MemberClass", typeof<string>, memberClass)
        instanceTy.AddMember(memberClassField)

        let memberCodeField = ProvidedField.Literal("MemberCode", typeof<string>, memberCode)
        instanceTy.AddMember(memberCodeField)

        subsystemCode |> strToOption |> Option.iter (fun value ->
            let subsystemCodeField = ProvidedField.Literal("SubsystemCode", typeof<string>, value)
            instanceTy.AddMember(subsystemCodeField)
        )

        let server = Http.SecurityServer(Uri(securityServerUriString), fingerprint)

        // Type which holds information about producers defined in selected instance.
        instanceTy.AddMember(createProducersType server clientId xRoadInstance forceRefresh)

        // Type which holds information about central services defined in selected instance.
        instanceTy.AddMember(createCentralServicesType server xRoadInstance forceRefresh)

        instanceTy

    let createTypes () =
        let serverTy = ProvidedTypeDefinition(asm, ns, "LoadXRoadInstance", Some typeof<obj>)
        serverTy.AddXmlDoc("Type provider which collects data from selected X-Road instance.")

        let staticParameters =
            [ ProvidedStaticParameter("SecurityServerUri", typeof<string>), "X-Road security server uri which is used to connect to that X-Road instance."
              ProvidedStaticParameter("ClientIdentifier", typeof<string>), "Client identifier used to access X-Road infrastructure (MEMBER or SUBSYSTEM)."
              ProvidedStaticParameter("ForceRefresh", typeof<bool>, false), "When `true`, forces type provider to refresh data from security server."
              trustedCertificateParameter () ]
            |> toStaticParams

        serverTy.DefineStaticParameters(staticParameters, createServerInstanceType)

        [serverTy]

    do this.AddNamespace(ns, createTypes())

type private ServiceDescriptionSource =
    | MetaService of server: string * client: string * service: string * schemaBaseUri: string
    | WsdlLocation of string
    | InlineWsdl of input: string * resolutionFolder: string

type private CachedDescription =
    { IsCurrent: unit -> bool
      Generate: string -> ProvidedTypeDefinition }

[<TypeProvider>]
type XRoadServiceProvider (config: TypeProviderConfig) as this =
    inherit TypeProviderForNamespaces (config, assemblyReplacementMap=[("FSharp.Data.XRoad.DesignTime", "FSharp.Data.XRoad")])

    let ns = "FSharp.Data.XRoad"
    let asm = Assembly.GetExecutingAssembly()

    // check we contain a copy of runtime files, and are not referencing the runtime DLL
    do assert (typeof<XRoadMemberIdentifier>.Assembly.GetName().Name = asm.GetName().Name)

    let descriptions = Http.BoundedCache<ServiceDescriptionSource * GenerationOptions, CachedDescription>(8)
    let http = createHttpClient this
    do this.Disposing.Add(fun _ -> descriptions.Close())

    let generateServiceType typeName (schema: ProducerDescription) onFailure =
        let asm = ProvidedAssembly()
        asm.OnCompilationFailure <- onFailure
        let serviceTy = ProvidedTypeDefinition(asm, ns, typeName, Some typeof<obj>, isErased=false)
        serviceTy.AddMembers(Builder.buildServiceTypeMembers schema)
        asm.AddTypes([serviceTy])
        serviceTy

    let reloadOrGenerateServiceType typeName source options refresh getSchema =
        // Cache the parsed description and its complete schema graph together.
        // Refresh and eviction also retire every type generated from that graph.
        let load () =
            let files = Http.LocalInputs()
            let schema = getSchema files
            // Assembly emission can happen after a newer refresh. Mark only
            // the description that produced the failed assembly as stale.
            let mutable failed = false
            let invalidate () = Volatile.Write(&failed, true)
            let isCurrent () = not (Volatile.Read(&failed)) && files.IsCurrent
            let types = Http.BoundedCache<string, ProvidedTypeDefinition>(8)
            let generate name = types.GetOrLoad name false (fun () -> generateServiceType name schema invalidate)
            generate typeName |> ignore
            { IsCurrent = isCurrent; Generate = generate }
        let description = descriptions.GetValidOrLoad (source, options) refresh (fun entry -> entry.IsCurrent()) load
        description.Generate typeName

    let generateInstanceUsingMetaService typeName (MetaServiceArguments (server, clientId, serviceId, schemaBaseUri, options, refresh)) =
        let source = MetaService(server.Uri.OriginalString, clientId, serviceId, schemaBaseUri)
        reloadOrGenerateServiceType typeName source options refresh (fun files ->
            let referenceBase =
                match Uri.TryCreate(schemaBaseUri, UriKind.Absolute) with
                | _ when String.IsNullOrWhiteSpace(schemaBaseUri) -> None
                | true, uri when uri.UserInfo = "" && (uri.IsFile || (Http.isHttp uri && Http.hasExactHost uri)) -> Some uri
                | _ -> invalidOp "SchemaBaseUri must be an absolute file, HTTP or HTTPS URI without credentials."
            let clientId = XRoadMemberIdentifier.Parse(clientId)
            let serviceId = XRoadServiceIdentifier.Parse(serviceId)
            let document = http.GetWsdl server clientId serviceId
            ProducerDescription.Load(http, document, options, securityServerUri = server.Uri, ?schemaBaseUri = referenceBase, localInputs = files)
        )

    let generateInstanceUsingServiceDescription typeName args =
        match generationArguments args with
        | [| location; language; filter; origins; fingerprint |], refresh ->
            let uri = Http.resolveUri config.ResolutionFolder location
            let options = options language filter origins (Http.trustedCertificate uri fingerprint)
            reloadOrGenerateServiceType typeName (WsdlLocation uri.OriginalString) options refresh (fun files ->
                ProducerDescription.Load(http, uri, options, files))
        | _ -> failwith "never"

    let generateInstanceFromString typeName (WsdlArguments (input, options, refresh)) =
        let folder = config.ResolutionFolder
        reloadOrGenerateServiceType typeName (InlineWsdl(input, folder)) options refresh (fun files ->
            let document = XDocument.Parse(input, LoadOptions.SetLineInfo)
            ProducerDescription.Load(http, document, options, folder, files)
        )

    let forceRefreshParameter () =
        ProvidedStaticParameter("ForceRefresh", typeof<bool>, false),
        "Set to true to reload the service description and its XML schemas each time the compiler invokes the provider."

    let allowedSchemaOriginsParameter () =
        ProvidedStaticParameter("AllowedSchemaOrigins", typeof<string>, ""),
        "Comma-separated list of additional HTTP or HTTPS origins for XML schemas, for example https://schemas.example.org:8443."

    let metaServiceStaticParameters = [
        ProvidedStaticParameter("SecurityServerUri", typeof<string>), "Security server uri which is used to access X-Road meta services."
        ProvidedStaticParameter("ClientIdentifier", typeof<string>), "Client identifier used to access X-Road infrastructure (MEMBER or SUBSYSTEM)."
        ProvidedStaticParameter("ServiceIdentifier", typeof<string>), "Service identifier (in format of `SERVICE:EE/BUSINESS/123456789/highsecurity/getSecureData/v1`)."
        ProvidedStaticParameter("LanguageCode", typeof<string>, "et"), "Specify language code that is extracted as documentation tooltips. Default value is estonian (et)."
        ProvidedStaticParameter("Filter", typeof<string>, ""), "Comma separated list of operations which should be included in definitions. By default, all operations are included."
        ProvidedStaticParameter("SchemaBaseUri", typeof<string>, ""), "Absolute base URI for relative schema locations in the getWsdl attachment. End a directory URI with '/'. This grants no network access."
        allowedSchemaOriginsParameter ()
        trustedCertificateParameter ()
        forceRefreshParameter ()
    ]

    let serviceDescriptionStaticParameters = [
        ProvidedStaticParameter("Uri", typeof<string>), "WSDL document location (either local file or network resource)."
        ProvidedStaticParameter("LanguageCode", typeof<string>, "et"), "Specify language code that is extracted as documentation tooltips. Default value is estonian (et)."
        ProvidedStaticParameter("Filter", typeof<string>, ""), "Comma separated list of operations which should be included in definitions. By default, all operations are included."
        allowedSchemaOriginsParameter ()
        trustedCertificateParameter ()
        forceRefreshParameter ()
    ]

    let fromStringStaticParameters = [
        ProvidedStaticParameter("Input", typeof<string>), "WSDL document as string input."
        ProvidedStaticParameter("LanguageCode", typeof<string>, "et"), "Specify language code that is extracted as documentation tooltips. Default value is estonian (et)."
        ProvidedStaticParameter("Filter", typeof<string>, ""), "Comma separated list of operations which should be included in definitions. By default, all operations are included."
        allowedSchemaOriginsParameter ()
        forceRefreshParameter ()
    ]

    let createTypes () = [
        let metaServiceGeneratorType = ProvidedTypeDefinition(asm, ns, "GenerateTypesUsingMetaService", Some typeof<obj>, isErased=false)
        metaServiceGeneratorType.AddXmlDoc("Type provider for generating service interfaces and data types for specific X-Road producer using security server meta services (getWsdl).")
        metaServiceGeneratorType.DefineStaticParameters(metaServiceStaticParameters |> toStaticParams, generateInstanceUsingMetaService)
        yield metaServiceGeneratorType

        let serviceDescriptionGeneratorType = ProvidedTypeDefinition(asm, ns, "GenerateTypesUsingServiceDescription", Some typeof<obj>, isErased=false)
        serviceDescriptionGeneratorType.AddXmlDoc("Type provider for generating service interfaces and data types for specific X-Road producer.")
        serviceDescriptionGeneratorType.DefineStaticParameters(serviceDescriptionStaticParameters |> toStaticParams, generateInstanceUsingServiceDescription)
        yield serviceDescriptionGeneratorType

        let fromStringGeneratorType = ProvidedTypeDefinition(asm, ns, "GenerateTypesFromString", Some typeof<obj>, isErased=false)
        fromStringGeneratorType.AddXmlDoc("Type provider for generating service interfaces and data types for specific string input.")
        fromStringGeneratorType.DefineStaticParameters(fromStringStaticParameters |> toStaticParams, generateInstanceFromString)
        yield fromStringGeneratorType
    ]

    do this.AddNamespace(ns, createTypes())

[<TypeProviderAssembly>]
do ()
