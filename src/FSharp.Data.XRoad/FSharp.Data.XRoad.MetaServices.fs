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

[<Interface>]
type internal IMetaServices =
    [<XRoadOperation("getWsdl", null, ProtocolVersion = "4.0")>]
    [<XRoadRequiredHeaders(XmlNamespace.XRoad, "client", "service", "userId", "id", "protocolVersion")>]
    [<XRoadRequest("getWsdl", XmlNamespace.XRoad)>]
    [<XRoadResponse("getWsdlResponse", XmlNamespace.XRoad, ReturnType = typeof<GetWsdlResponse>)>]
    abstract GetWsdl: header: XRoadHeader * [<XRoadElement(MergeContent = true)>] request: GetWsdl -> MultipartResponse<GetWsdlResponse>

[<AutoOpen>]
module Runtime =
    open System
    open System.Threading

    // The provider, HttpClient and legacy download paths share the SOAP contract.
    let internal prepareWsdlCall (clientId: XRoadMemberIdentifier) (serviceId: XRoadServiceIdentifier) =
        let serviceVersion = match serviceId.ServiceVersion with null | "" -> Optional.Option.None<_>() | value -> Optional.Option.Some<_>(value)
        let header = XRoadHeader(Client = clientId, Producer = serviceId.Owner, ProtocolVersion = "4.0", UserId = "")
        let request = GetWsdl(ServiceCode = serviceId.ServiceCode, ServiceVersion = serviceVersion)
        let map = typeof<IMetaServices>.GetMethod("GetWsdl") |> Emit.getMethodMap
        let message = SoapMessage.serialize map NodaTime.Offset.Zero header [| request |]
        let readParts contentType body =
            let root, parts = MultipartMessage.readParts contentType body
            // getWsdl returns the description by position, without a cid reference in the SOAP body.
            SoapMessage.deserializeEnvelope map NodaTime.Offset.Zero root [] |> ignore
            parts
        message, readParts

    let internal wsdlAttachment (parts: MimePart list) =
        match parts with
        | part :: _ -> part
        | [] -> invalidOp "Missing getWsdl attachment."

    // The compiler must redact SOAP faults and deserializer errors before displaying them.
    let internal getWsdlAsync httpClient destination clientId serviceId (cancellationToken: CancellationToken) readSoap = task {
        cancellationToken.ThrowIfCancellationRequested()
        let message, readParts = prepareWsdlCall clientId serviceId
        let! contentType, body = (HttpClientTransport.send httpClient destination message cancellationToken).ConfigureAwait(false)
        cancellationToken.ThrowIfCancellationRequested()
        let attachment = readSoap (fun () -> readParts contentType body) |> wsdlAttachment
        cancellationToken.ThrowIfCancellationRequested()
        let description = MimeXml.readText attachment
        cancellationToken.ThrowIfCancellationRequested()
        return description
    }

    let downloadWsdl uri (client: XRoadMemberIdentifier) (service: XRoadServiceIdentifier) =
        let message, readParts = prepareWsdlCall client service
        let endpoint = { new AbstractEndpointDeclaration(Uri(uri)) }
        let contentType, body = WebRequestTransport.send endpoint message
        readParts contentType body |> wsdlAttachment |> MimeXml.readText

namespace FSharp.Data.XRoad

open System
open System.Net.Http
open System.Runtime.CompilerServices
open System.Runtime.InteropServices
open System.Threading

[<Extension>]
type XRoadServiceIdentifierExtensions =
    /// Retrieve the service description from the specified security server using the caller's HTTP client.
    [<Extension>]
    static member GetWsdlAsync(serviceId: XRoadServiceIdentifier, httpClient: HttpClient, clientId: XRoadMemberIdentifier,
                               destination: Uri, [<Optional>] cancellationToken: CancellationToken) =
        MetaServices.Runtime.getWsdlAsync httpClient destination clientId serviceId cancellationToken (fun read -> read ())

    /// Retrieve the service description from the security server at HttpClient.BaseAddress.
    [<Extension>]
    static member GetWsdlAsync(serviceId: XRoadServiceIdentifier, httpClient: HttpClient, clientId: XRoadMemberIdentifier,
                               [<Optional>] cancellationToken: CancellationToken) =
        serviceId.GetWsdlAsync(httpClient, clientId, null, cancellationToken)
