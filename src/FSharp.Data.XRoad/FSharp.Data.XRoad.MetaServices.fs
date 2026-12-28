namespace FSharp.Data.XRoad.MetaServices

open FSharp.Data.XRoad
open FSharp.Data.XRoad.Attributes
open FSharp.Data.XRoad.Protocol

[<XRoadType(LayoutKind.Sequence, IsAnonymous = true)>]
type GetWsdl () =
    [<XRoadElement("serviceCode", Namespace = XmlNamespace.XRoad)>] member val ServiceCode = Unchecked.defaultof<string> with get, set
    [<XRoadElement("serviceVersion", Namespace = XmlNamespace.XRoad)>] member val ServiceVersion = Optional.Option.None<string>() with get, set

[<XRoadType(LayoutKind.Sequence, IsAnonymous = true)>]
type GetWsdlResponse () =
    [<XRoadElement("serviceCode", Namespace = XmlNamespace.XRoad)>] member val ServiceCode = Unchecked.defaultof<string> with get, set
    [<XRoadElement("serviceVersion", Namespace = XmlNamespace.XRoad)>] member val ServiceVersion = Optional.Option.None<string>() with get, set

type internal MetaServicesEndpoint (uri) =
    inherit AbstractEndpointDeclaration (uri)

    [<XRoadOperation("getWsdl", null, ProtocolVersion = "4.0")>]
    [<XRoadRequiredHeaders(XmlNamespace.XRoad, "client", "service", "userId", "id", "protocolVersion")>]
    [<XRoadRequest("getWsdl", XmlNamespace.XRoad)>]
    [<XRoadResponse("getWsdlResponse", XmlNamespace.XRoad, ReturnType = typeof<GetWsdlResponse>)>]
    member this.GetWsdl(header: XRoadHeader, [<XRoadElement(MergeContent = true)>] request: GetWsdl) : MultipartResponse<GetWsdlResponse> =
        XRoadUtil.MakeServiceCall(this, "GetWsdl", header, [| request |]) |> unbox

[<AutoOpen>]
module Runtime =
    open System
    open System.IO
    open System.Reflection

    let private createWsdlRequest (clientId: XRoadMemberIdentifier) (serviceId: XRoadServiceIdentifier) =
        let serviceVersion = match serviceId.ServiceVersion with "" -> Optional.Option.None<_>() | value -> Optional.Option.Some<_>(value)
        let header = XRoadHeader(Client = clientId, Producer = serviceId.Owner, ProtocolVersion = "4.0", UserId = "")
        let request = GetWsdl(ServiceCode = serviceId.ServiceCode, ServiceVersion = serviceVersion)
        header, request

    // Let the provider use the same SOAP contract with its own HTTP transport.
    let internal prepareWsdlCall clientId serviceId =
        let header, request = createWsdlRequest clientId serviceId
        let flags = BindingFlags.Instance ||| BindingFlags.Public ||| BindingFlags.NonPublic
        let map = typeof<MetaServicesEndpoint>.GetMethod("GetWsdl", flags) |> Emit.getMethodMap
        let message = SoapMessage.serialize map NodaTime.Offset.Zero header [| request |]
        let readParts contentType body = SoapMessage.deserialize map NodaTime.Offset.Zero contentType body |> snd
        message.Body, readParts

    let internal openWsdlStream uri clientId serviceId : Stream =
        let header, request = createWsdlRequest clientId serviceId
        let endpoint = MetaServicesEndpoint(Uri(uri))
        let response = endpoint.GetWsdl(header, request)
        response.Parts[0].OpenStream()

    let downloadWsdl uri (client: XRoadMemberIdentifier) (service: XRoadServiceIdentifier) =
        use stream = openWsdlStream uri client service
        use reader = new StreamReader(stream)
        reader.ReadToEnd()
