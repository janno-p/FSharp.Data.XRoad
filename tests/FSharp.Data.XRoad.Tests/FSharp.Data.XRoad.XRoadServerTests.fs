module FSharp.Data.XRoad.XRoadServerTests

open FSharp.Data.XRoad
open FsUnit.Xunit
open FsUnitTyped
open System
open Xunit

type MemberServerType = LoadXRoadInstance<"urn:securityserver", "MEMBER:EE/BUSINESS/123456789">
type SubsystemServerType = LoadXRoadInstance<"urn:securityserver", "SUBSYSTEM:EE/BUSINESS/123456789/generic-consumer">

[<Fact>]
let ``Static parameters are converted into member properties`` () =
    MemberServerType.UriString |> shouldEqual "urn:securityserver"
    MemberServerType.IdentifierString |> shouldEqual "MEMBER:EE/BUSINESS/123456789"
    MemberServerType.XRoadInstance |> shouldEqual "EE"
    MemberServerType.MemberClass |> shouldEqual "BUSINESS"
    MemberServerType.MemberCode |> shouldEqual "123456789"
    // MemberServerType.SubsystemCode |> shouldEqual "generic-consumer" // should not exist
    MemberServerType.Identifier.ToString() |> shouldEqual "MEMBER:EE/BUSINESS/123456789"

[<Fact>]
let ``Static parameters are converted into subsystem properties`` () =
    SubsystemServerType.UriString |> shouldEqual "urn:securityserver"
    SubsystemServerType.IdentifierString |> shouldEqual "SUBSYSTEM:EE/BUSINESS/123456789/generic-consumer"
    SubsystemServerType.XRoadInstance |> shouldEqual "EE"
    SubsystemServerType.MemberClass |> shouldEqual "BUSINESS"
    SubsystemServerType.MemberCode |> shouldEqual "123456789"
    SubsystemServerType.SubsystemCode |> shouldEqual "generic-consumer"
    SubsystemServerType.Identifier.ToString() |> shouldEqual "SUBSYSTEM:EE/BUSINESS/123456789/generic-consumer"

let private download (uri: Uri) =
    let client = XRoadMemberIdentifier("EE", "GOV", "123", "client")
    let service = XRoadServiceIdentifier(XRoadMemberIdentifier("EE", "GOV", "456", "registry"), "lookup", "v1")
    MetaServices.Runtime.downloadWsdl uri.AbsoluteUri client service

[<Fact>]
let ``Runtime getWsdl returns the complete decoded attachment`` () =
    let wsdl = """<definitions xmlns="http://schemas.xmlsoap.org/wsdl/" targetNamespace="urn:registry"/>"""
    let actual, _ = SoapServer.replyWithWsdl wsdl download
    Assert.Equal(wsdl, actual)

let malformedWsdlResponses = SoapServer.malformedWsdlResponses

[<Theory>]
[<MemberData(nameof malformedWsdlResponses)>]
let ``Runtime getWsdl rejects malformed responses`` (reason: string, contentType: string, body: byte[]) =
    SoapServer.checkMalformedResponse (fun () ->
        use server = new SoapServer.Server(fun _ stream -> SoapServer.respond stream contentType body)
        let error = Assert.Throws<Exception>(fun () -> download server.Uri |> ignore)
        Assert.Contains(reason, error.Message)
        Assert.Single(server.Requests) |> ignore)
