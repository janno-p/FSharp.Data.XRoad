module FSharp.Data.XRoad.Serialization.SwaRef

open FSharp.Data.XRoad
open FSharp.Data.XRoad.Attributes
open FsUnit.Xunit
open FsUnitTyped
open System.Net.Http
open System.Text
open Optional.Unsafe
open Xunit

let [<Literal>] PRODUCER_NAMESPACE = "http://test.x-road.eu/"

[<XRoadType(LayoutKind.Sequence)>]
type HasSwaRef () =
    [<XRoadElement(IsNullable=true, TypeHint = TypeHint.SwaRef)>]
    member val Datafile = Unchecked.defaultof<BinaryContent> with get, set

[<XRoadType("ProcessingStatus", LayoutKind.Sequence, Namespace = "http://stat-v6.x-road.eu")>]
type ProcessingStatus() =
    [<XRoadElement(-1, "", MergeContent = true, TypeHint = TypeHint.Token)>]
    member val BaseValue = Unchecked.defaultof<string> with get, set
    static member val _0 = ProcessingStatus(BaseValue = "0")
    static member val _1 = ProcessingStatus(BaseValue = "1")

[<XRoadType("ValidationResult", LayoutKind.Sequence, Namespace="http://stat-v6.x-road.eu")>]
type ValidationResult() =
    [<XRoadElement(-1, "", MergeContent = true, TypeHint = TypeHint.Token)>]
    member val BaseValue = Unchecked.defaultof<string> with get, set
    static member val _0 = ValidationResult(BaseValue = "0")
    static member val _1 = ValidationResult(BaseValue = "1")
    static member val _2 = ValidationResult(BaseValue = "2")

[<XRoadType("ReturnErrorResponse", LayoutKind.Sequence, Namespace="http://stat-v6.x-road.eu")>]
type ReturnErrorResponse() =
    [<XRoadElement(-1, "")>]
    member val ProcessingStatus = Unchecked.defaultof<ProcessingStatus> with get, set
    [<XRoadElement(-1, "")>]
    member val ValidationResult = Optional.Option.None<ValidationResult>() with get, set
    [<XRoadElement(-1, "", TypeHint = TypeHint.SwaRef)>]
    member val DataFile = Optional.Option.None<BinaryContent>() with get, set
    [<XRoadElement(-1, "", TypeHint = TypeHint.String)>]
    member val errorMessage = Optional.Option.None<string>() with get, set

[<Interface>]
type IServices =
    [<XRoadOperation("Service1", "v1", ProtocolVersion = "4.0")>]
    [<XRoadRequest("Service1", PRODUCER_NAMESPACE)>]
    [<XRoadResponse("Service1Response", PRODUCER_NAMESPACE)>]
    abstract Service1: [<XRoadElement>] request: HasSwaRef -> HasSwaRef
    [<XRoadOperation("Service2", "v1", ProtocolVersion = "4.0")>]
    [<XRoadRequest("Service2", PRODUCER_NAMESPACE)>]
    [<XRoadResponse("Service2Response", PRODUCER_NAMESPACE)>]
    abstract Service2: [<XRoadElement>] response: ReturnErrorResponse -> ReturnErrorResponse

let internal serialize = serialize typeof<IServices> PRODUCER_NAMESPACE
let internal serialize' = serialize (SerializerContext())

let testAttachment = BinaryContent.Create(Encoding.UTF8.GetBytes("test"))

let internal deserializerContext =
    let ctx = SerializerContext()
    ctx.Attachments.Add("test-id", testAttachment)
    ctx

let internal deserialize = deserialize typeof<IServices>
let internal deserialize' = deserialize deserializerContext

[<Fact>]
let ``can serialize null swaRef content`` () =
    serialize' "Service1" [| HasSwaRef() |> box |]
    |> shouldEqual """<?xml version="1.0" encoding="utf-8"?><Body xmlns:xsi="http://www.w3.org/2001/XMLSchema-instance" xmlns:tns="http://test.x-road.eu/" xmlns:test="testns"><tns:Service1><request><Datafile xsi:nil="true" /></request></tns:Service1></Body>"""

[<Fact>]
let ``can serialize swaRef content`` () =
    let content = Encoding.UTF8.GetBytes("test")
    let datafile = BinaryContent.Create("test-id", content)
    serialize' "Service1" [| HasSwaRef(Datafile = datafile) |> box |]
    |> shouldEqual """<?xml version="1.0" encoding="utf-8"?><Body xmlns:xsi="http://www.w3.org/2001/XMLSchema-instance" xmlns:tns="http://test.x-road.eu/" xmlns:test="testns"><tns:Service1><request><Datafile>cid:test-id</Datafile></request></tns:Service1></Body>"""

[<Fact>]
let ``A multipart request carries the SOAP root and attachment through HTTP content`` () = task {
    let bytes = [| 0uy; 255uy; 13uy; 10uy; 128uy |]
    let payload = HasSwaRef(Datafile = BinaryContent.Create("report@example", bytes))
    use request = serializeRequest typeof<IServices> "Service1" (XRoadHeader(Id = "call-1")) [| payload |]
    let contentType = request.Content.Headers.ContentType
    contentType.MediaType |> shouldEqual "multipart/related"
    request.Headers.GetValues("MIME-Version") |> Seq.exactlyOne |> shouldEqual "1.0"
    let parameter name =
        contentType.Parameters |> Seq.find (fun p -> p.Name = name) |> fun p -> p.Value.Trim('"')
    let root = parameter "start"
    let boundary = parameter "boundary"
    let! body = request.Content.ReadAsByteArrayAsync()
    let text = Encoding.ASCII.GetString(body)
    Assert.Contains($"Content-ID: {root}\r\n", text)
    Assert.Contains("<Datafile>cid:report@example</Datafile>", text)
    let marker = "Content-ID: <report@example>\r\n\r\n"
    Assert.Contains(marker, text)
    let start = text.IndexOf(marker, System.StringComparison.Ordinal) + marker.Length
    body[start..start + bytes.Length - 1] |> shouldEqual bytes
    text.Substring(start + bytes.Length) |> shouldEqual $"\r\n--{boundary}--\r\n"
}

[<Fact>]
let ``can deserialize null swaRef content`` () =
    let hsr =
        """<?xml version="1.0" encoding="utf-8"?><Body xmlns:xsi="http://www.w3.org/2001/XMLSchema-instance" xmlns:tns="http://test.x-road.eu/" xmlns:test="testns"><tns:Service1><Datafile xsi:nil="true" /></tns:Service1></Body>"""
        |> deserialize' "Service1"
        |> unbox<HasSwaRef>
    hsr.Datafile |> should be Null

[<Fact>]
let ``can deserialize swaRef content`` () =
    let hsr =
        """<?xml version="1.0" encoding="utf-8"?><Body xmlns:xsi="http://www.w3.org/2001/XMLSchema-instance" xmlns:tns="http://test.x-road.eu/" xmlns:test="testns"><tns:Service1><Datafile>cid:test-id</Datafile></tns:Service1></Body>"""
        |> deserialize' "Service1"
        |> unbox<HasSwaRef>
    hsr.Datafile |> should be (sameAs testAttachment)

let private reportEnvelope = """<soap:Envelope xmlns:soap="http://schemas.xmlsoap.org/soap/envelope/">
        <soap:Body><tns:Service1Response xmlns:tns="http://test.x-road.eu/">
            <Datafile>cid:report@example</Datafile>
        </tns:Service1Response></soap:Body>
    </soap:Envelope>"""

let private readReport (report: HttpContent) = task {
    use response = new HttpResponseMessage()
    let parts = new MultipartContent("related", "example-boundary")
    response.Content <- parts
    parts.Add(new StringContent(reportEnvelope, Encoding.UTF8, "text/xml"))
    parts.Add(report)
    return! deserializeResponse typeof<IServices> "Service1" response.Content
}

[<Fact>]
let ``A referenced attachment rejects duplicate MIME headers`` () = task {
    for fields in SoapServer.duplicatePartHeaders do
        let body = SoapServer.multipartBody [[ "Content-Type: text/xml"; ""; reportEnvelope ]; fields @ [ ""; "report" ]]
        use content = new ByteArrayContent(body)
        content.Headers.ContentType <- Headers.MediaTypeHeaderValue.Parse("multipart/related; boundary=parts")
        let! error = Assert.ThrowsAsync<System.InvalidOperationException>(fun () -> deserializeResponse typeof<IServices> "Service1" content)
        Assert.Equal("Duplicate MIME header.", error.Message)
}

[<Fact>]
let ``An unnamed part cannot satisfy a reference by content ID`` () = task {
    let report = new ByteArrayContent([| 0uy |])
    report.Headers.ContentLocation <- System.Uri("https://example.org/report.bin")
    let! error = Assert.ThrowsAsync<System.Exception>(fun () -> readReport report)
    Assert.Contains("Missing attachment Content-ID", error.Message)
    for id in SoapServer.emptyContentIds do
        let part = new ByteArrayContent([| 0uy |])
        part.Headers.TryAddWithoutValidation("Content-ID", id) |> ignore
        let! invalid = Assert.ThrowsAsync<System.InvalidOperationException>(fun () -> readReport part)
        Assert.Contains("Invalid content ID", invalid.Message)
}

[<Theory>]
[<InlineData("binary", "<report@example>")>]
[<InlineData("quoted-printable", "<report@example> (report)")>]
let ``A referenced attachment remains readable after disposing the HTTP response`` (transferEncoding: string, contentId: string) = task {
    let bytes = [| 13uy; 10uy; 0uy; 255uy; 13uy; 10uy; 128uy; 0uy; 13uy; 10uy |]
    let encoded =
        match transferEncoding with
        | "quoted-printable" -> Encoding.ASCII.GetBytes(" \t\r\n=00=FF\t\r\n=80=00\r\n ")
        | _ -> bytes
    let content = new ByteArrayContent(encoded)
    content.Headers.Add("Content-Transfer-Encoding", transferEncoding)
    content.Headers.Add("Content-ID", contentId)
    let! result, attachments = readReport content
    let report = (unbox<HasSwaRef> result).Datafile
    report.ContentID |> shouldEqual "report@example"
    report.GetBytes() |> shouldEqual bytes
    let part = attachments |> Seq.exactlyOne
    part.ContentID |> shouldEqual "report@example"
    part.GetBytes() |> shouldEqual bytes
}

[<Fact>]
let ``can deserialize empty swaRef content`` () =
    let hsr =
        """<?xml version="1.0" encoding="utf-8"?><Body xmlns:xsi="http://www.w3.org/2001/XMLSchema-instance" xmlns:tns="http://test.x-road.eu/" xmlns:test="testns"><tns:Service1><Datafile></Datafile></tns:Service1></Body>"""
        |> deserialize' "Service1"
        |> unbox<HasSwaRef>
    hsr.Datafile |> should not' (be Null)
    hsr.Datafile.GetBytes() |> shouldBeEmpty

[<Fact>]
let ``deserialize estat response`` () =
    let response =
        """<?xml version="1.0" encoding="utf-8"?><Body xmlns:xsi="http://www.w3.org/2001/XMLSchema-instance" xmlns:tns="http://test.x-road.eu/" xmlns:test="testns"><tns:Service2><ProcessingStatus></ProcessingStatus><ValidationResult></ValidationResult><DataFile>cid:test-id</DataFile><errorMessage>Could not find validation report on ticket 8f7758ac-cc32-4965-ab50-85e3d1f411df</errorMessage></tns:Service2></Body>"""
        |> deserialize' "Service2"
        |> unbox<ReturnErrorResponse>
    response |> should not' (be Null)
    response.DataFile.HasValue |> should be True
    response.DataFile.ValueOrFailure().GetBytes() |> shouldHaveLength 4
    response.ProcessingStatus.BaseValue |> should be EmptyString
    response.ValidationResult.HasValue |> should be True
    response.ValidationResult.ValueOrFailure().BaseValue |> should be EmptyString
    response.errorMessage.HasValue |> should be True
    response.errorMessage.ValueOrFailure() |> shouldEqual "Could not find validation report on ticket 8f7758ac-cc32-4965-ab50-85e3d1f411df"
