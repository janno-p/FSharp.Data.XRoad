namespace FSharp.Data.XRoad

open NodaTime
open System
open System.Collections.Generic
open System.IO
open System.Net
open System.Security.Cryptography.X509Certificates
open System.Xml
open System.Xml.Linq

[<RequireQualifiedAccess>]
module internal XmlNamespace =
    let [<Literal>] Http = "http://schemas.xmlsoap.org/soap/http"
    let [<Literal>] Mime = "http://schemas.xmlsoap.org/wsdl/mime/"
    let [<Literal>] Soap = "http://schemas.xmlsoap.org/wsdl/soap/"
    let [<Literal>] SoapEnc = "http://schemas.xmlsoap.org/soap/encoding/"
    let [<Literal>] SoapEnv = "http://schemas.xmlsoap.org/soap/envelope/"
    let [<Literal>] Wsdl = "http://schemas.xmlsoap.org/wsdl/"
    let [<Literal>] Wsi = "http://ws-i.org/profiles/basic/1.1/xsd"
    let [<Literal>] Xmime = "http://www.w3.org/2005/05/xmlmime"
    let [<Literal>] Xml = "http://www.w3.org/XML/1998/namespace"
    let [<Literal>] Xmlns = "http://www.w3.org/2000/xmlns/";
    let [<Literal>] Xop = "http://www.w3.org/2004/08/xop/include"
    let [<Literal>] XRoad = "http://x-road.eu/xsd/xroad.xsd"
    let [<Literal>] XRoadIdentifiers = "http://x-road.eu/xsd/identifiers"
    let [<Literal>] XRoadRepresentation = "http://x-road.eu/xsd/representation.xsd"
    let [<Literal>] Xsd = "http://www.w3.org/2001/XMLSchema"
    let [<Literal>] Xsi = "http://www.w3.org/2001/XMLSchema-instance"

    /// Defines namespaces which are handled separately (not generated).
    let predefined =
        [ Http; Mime; Soap; SoapEnc; SoapEnv; Wsdl; Wsi; Xmime; Xml; Xmlns; Xop; Xsd; Xsi; XRoad; XRoadIdentifiers; XRoadRepresentation ]

[<AutoOpen>]
module internal Helpers =
    open System.Text.RegularExpressions

    let [<Literal>] CENTRAL_SERVICE_OBJECT_ID = "CENTRALSERVICE"
    let [<Literal>] MEMBER_OBJECT_ID = "MEMBER"
    let [<Literal>] SERVICE_OBJECT_ID = "SERVICE"
    let [<Literal>] SUBSYSTEM_OBJECT_ID = "SUBSYSTEM"

    let (|Regex|_|) pattern input =
        match Regex.Match(input, pattern) with m when m.Success -> Some(input) | _ -> None

    let getUUID () =
        Guid.NewGuid().ToString()

    let getSystemTypeName = function
        | "NodaTime.OffsetDate" -> Some(XmlQualifiedName("date", XmlNamespace.Xsd))
        | "NodaTime.OffsetDateTime" -> Some(XmlQualifiedName("dateTime", XmlNamespace.Xsd))
        | "NodaTime.OffsetTime" -> Some(XmlQualifiedName("time", XmlNamespace.Xsd))
        | "NodaTime.Period" -> Some(XmlQualifiedName("duration", XmlNamespace.Xsd))
        | "System.String" -> Some(XmlQualifiedName("string", XmlNamespace.Xsd))
        | "System.Boolean" -> Some(XmlQualifiedName("boolean", XmlNamespace.Xsd))
        | "System.Decimal" -> Some(XmlQualifiedName("decimal", XmlNamespace.Xsd))
        | "System.Double" -> Some(XmlQualifiedName("double", XmlNamespace.Xsd))
        | "System.Float" -> Some(XmlQualifiedName("float", XmlNamespace.Xsd))
        | "System.Int32" -> Some(XmlQualifiedName("int", XmlNamespace.Xsd))
        | "System.Numerics.BigInteger" -> Some(XmlQualifiedName("integer", XmlNamespace.Xsd))
        | "System.Int64" -> Some(XmlQualifiedName("long", XmlNamespace.Xsd))
        | _ -> None

    let strToOption value =
        match value with null | "" -> None | _ -> Some(value)

/// Represents identifiers of central services.
[<AllowNullLiteral>]
type public XRoadCentralServiceIdentifier(xRoadInstance, serviceCode) =
    /// Code identifying the instance of the X-Road system.
    member val XRoadInstance = xRoadInstance with get

    /// The service code is chosen by the service provider.
    member val ServiceCode = serviceCode with get

    /// X-Road identifier ObjectId for central service identifier
    member val ObjectId = CENTRAL_SERVICE_OBJECT_ID with get

    override _.ToString() =
        $"%s{CENTRAL_SERVICE_OBJECT_ID}:%s{xRoadInstance}/%s{serviceCode}"

    /// Parse XRoadCentralServiceIdentifier from string representation.
    /// Value is expected to be in central service (CENTRALSERVICE:[X-Road instance]/[service code]; for example CENTRALSERVICE:EE/populationRegister_personData) format.
    static member Parse(value: string) =
        match value.Split([| ':' |]) with
        | [| CENTRAL_SERVICE_OBJECT_ID; value |] ->
            match value.Split([| '/' |]) with
            | [| xRoadInstance; serviceCode |] -> XRoadCentralServiceIdentifier(xRoadInstance, serviceCode)
            | _ -> failwith $"Invalid central service identifier: %s{value}"
        | _ -> failwith $"Invalid central service identifier: %s{value}"

/// Represents identifiers that can be used by the service clients, namely X-Road members and subsystems.
[<AllowNullLiteral>]
type public XRoadMemberIdentifier(xRoadInstance, memberClass, memberCode, subsystemCode) =
    new (xRoadInstance, memberClass, memberCode) = XRoadMemberIdentifier(xRoadInstance, memberClass, memberCode, "")

    /// Code identifying the instance of the X-Road system.
    member val XRoadInstance = xRoadInstance with get

    /// Code identifying the member class (e.g., government agency, private enterprise, physical person).
    member val MemberClass = memberClass with get

    /// Member code that uniquely identifies the given X-Road member within its member class.
    member val MemberCode = memberCode with get

    /// Subsystem code is chosen by the X-Road member and it must be unique among the subsystems of this member.
    member val SubsystemCode = subsystemCode with get

    /// X-Road identifier ObjectId for member identifier
    member val ObjectId = (match subsystemCode with null | "" -> MEMBER_OBJECT_ID | _ -> SUBSYSTEM_OBJECT_ID) with get

    override _.ToString() =
        let owner = $"%s{xRoadInstance}/%s{memberClass}/%s{memberCode}"
        match subsystemCode with
        | null | "" -> $"%s{MEMBER_OBJECT_ID}:%s{owner}"
        | _ -> $"%s{SUBSYSTEM_OBJECT_ID}:%s{owner}/%s{subsystemCode}"

    /// Parse XRoadMemberIdentifier from string representation.
    /// Value is expected to be in member (MEMBER:[X-Road instance]/[member class]/[member code]; for example "MEMBER:EE/BUSINESS/123456789")
    /// or subsystem format (SUBSYSTEM:[subsystem owner]/[subsystem code] where subsystem owner is member identifier without prefix; for example "SUBSYSTEM:EE/BUSINESS/123456789/highsecurity").
    static member Parse(value: string) =
        match value.Split([| ':' |], 2) with
        | [| MEMBER_OBJECT_ID; value |] ->
            match value.Split('/') with
            | [| xRoadInstance; memberClass; memberCode |] -> XRoadMemberIdentifier(xRoadInstance, memberClass, memberCode)
            | _ -> failwith $"Invalid member identifier: %s{value}"
        | [| SUBSYSTEM_OBJECT_ID; value |] ->
            match value.Split('/') with
            | [| xRoadInstance; memberClass; memberCode; subsystemCode |] -> XRoadMemberIdentifier(xRoadInstance, memberClass, memberCode, subsystemCode)
            | _ -> failwith $"Invalid subsystem identifier: %s{value}"
        | _ -> failwith $"Invalid owner identifier: %s{value}"

/// Represents identifiers of services.
[<AllowNullLiteral>]
type public XRoadServiceIdentifier(owner: XRoadMemberIdentifier, serviceCode, serviceVersion) =
    static let isCompactVersion = function
        | null -> false
        | Regex @"^v[0-9]+\z" _ -> true
        | _ -> false

    new (owner: XRoadMemberIdentifier, serviceCode) = XRoadServiceIdentifier(owner, serviceCode, "")

    /// Service owners identifier
    member val Owner = owner with get

    /// The service code is chosen by the service provider.
    member val ServiceCode = serviceCode with get

    /// Version is optional and can be used to distinguish between technically incompatible versions of the same basic service.
    member val ServiceVersion = serviceVersion with get

    /// X-Road identifier ObjectId for service identifier
    member val ObjectId = SERVICE_OBJECT_ID with get

    override _.ToString() =
        // Keep the empty segment when omitting it would change how Parse routes the service.
        let suffix =
            match strToOption owner.SubsystemCode, strToOption serviceVersion with
            | None, None -> serviceCode
            | None, Some version when isCompactVersion version -> $"{serviceCode}/{version}"
            | Some subsystem, None when not (isCompactVersion serviceCode) -> $"{subsystem}/{serviceCode}"
            | _ -> $"{owner.SubsystemCode}/{serviceCode}/{serviceVersion}"
        $"{SERVICE_OBJECT_ID}:{owner.XRoadInstance}/{owner.MemberClass}/{owner.MemberCode}/{suffix}"

    /// Parse XRoadServiceIdentifier from string representation.
    /// Value is expected to be in member (SERVICE:[service provider]/[service code]/[service version]; for example "SERVICE:EE/BUSINESS/123456789/highsecurity/getSecureData/v1")
    /// where service provider is either member or subsystem identifier without prefix and service version part is optional.
    /// With five segments, a final v followed by digits denotes a member service version.
    /// To disambiguate, include all six segments with an empty subsystem or version as needed.
    static member Parse(value: string) =
        match value.Split([| ':' |], 2) with
        | [| SERVICE_OBJECT_ID; value |] ->
            match value.Split('/') with
            | [| xRoadInstance; memberClass; memberCode; serviceCode |] ->
                XRoadServiceIdentifier(XRoadMemberIdentifier(xRoadInstance, memberClass, memberCode, ""), serviceCode, "")
            | [| xRoadInstance; memberClass; memberCode; serviceCode; serviceVersion |] when isCompactVersion serviceVersion ->
                XRoadServiceIdentifier(XRoadMemberIdentifier(xRoadInstance, memberClass, memberCode, ""), serviceCode, serviceVersion)
            | [| xRoadInstance; memberClass; memberCode; subsystemCode; serviceCode |] ->
                XRoadServiceIdentifier(XRoadMemberIdentifier(xRoadInstance, memberClass, memberCode, subsystemCode), serviceCode, "")
            | [| xRoadInstance; memberClass; memberCode; subsystemCode; serviceCode; serviceVersion |] ->
                XRoadServiceIdentifier(XRoadMemberIdentifier(xRoadInstance, memberClass, memberCode, subsystemCode), serviceCode, serviceVersion)
            | _ -> failwith $"Invalid member identifier: %s{value}"
        | _ -> failwith $"Invalid owner identifier: %s{value}"

/// Combines X-Road SOAP headers for X-Road v6.
[<AllowNullLiteral>]
type public XRoadHeader() =
    // Copy-constructor which initializes new header instance based on given argument.
    new (other: XRoadHeader) as this = XRoadHeader() then
        if not (other |> isNull) then
            this.CentralService <- other.CentralService
            this.Client <- other.Client
            this.Id <- other.Id
            this.Issue <- other.Issue
            this.Producer <- other.Producer
            this.ProtocolVersion <- other.ProtocolVersion
            this.RequestHash <- other.RequestHash
            this.RequestHashAlgorithm <- other.RequestHashAlgorithm
            this.Unresolved <- other.Unresolved
            this.UserId <- other.UserId
    /// Identifies a service client – an entity that initiates the service call.
    member val Client = Unchecked.defaultof<XRoadMemberIdentifier> with get, set
    /// Identifies the service that is invoked by the request.
    member val Producer = Unchecked.defaultof<XRoadMemberIdentifier> with get, set
    /// Identifies the central service that is invoked by the request.
    member val CentralService = Unchecked.defaultof<XRoadCentralServiceIdentifier> with get, set
    /// User whose action initiated the request. The user ID should be prefixed with two-letter ISO country code (e.g., EE12345678901).
    member val UserId = "" with get, set
    /// For responses, this field contains a Base64 encoded hash of the request SOAP message.
    /// This field is automatically filled in by the service provider's security server.
    member val RequestHash = "" with get, set
    /// Identifies the hash algorithm that was used to calculate the value of the requestHash field.
    /// The algorithms are specified as URIs listed in the XML-DSIG specification [DSIG].
    member val RequestHashAlgorithm = "" with get, set
    /// Identifies received application, issue or document that was the cause of the service request.
    /// This field may be used by the client information system to connect service requests (and responses) to working procedures.
    member val Issue = "" with get, set
    /// X-Road message protocol version. The value of this field MUST be 4.0
    member val ProtocolVersion = "" with get, set
    /// Unique identifier for this message. The recommended form of message ID is UUID.
    member val Id = "" with get, set
    /// Unresolved header elements.
    member val Unresolved = ResizeArray<XElement>() with get, set

type public ContentEncoding =
    | Binary = 0
    | Base64 = 1

type internal ContentType =
    | FileStorage of FileInfo
    | Data of byte[]

[<AllowNullLiteral>]
type public BinaryContent internal (contentID: string, content: ContentType) =
    member val ContentEncoding = ContentEncoding.Binary with get, set
    member val ContentID = (match contentID with null | "" -> getUUID() | _ -> contentID) with get
    member _.OpenStream() : Stream =
        match content with
        | FileStorage(file) -> upcast file.OpenRead()
        | Data(data) -> upcast new MemoryStream(data)
    member _.GetBytes() =
        match content with
        | FileStorage(file) -> File.ReadAllBytes(file.FullName)
        | Data(data) -> data
    static member Create(file) = BinaryContent("", FileStorage(file))
    static member Create(contentID, file) = BinaryContent(contentID, FileStorage(file))
    static member Create(data) = BinaryContent("", Data(data))
    static member Create(contentID, data) = BinaryContent(contentID, Data(data))

[<AllowNullLiteral>]
type internal SerializerContext() =
    let attachments = Dictionary<string, BinaryContent>()

    member val DefaultOffset = Offset() with get, set
    member val IsMtomMessage = false with get, set
    member val IsMultipart = false with get, set
    member val Attachments = attachments with get
    member this.AddAttachment(contentID, content, useXop) =
        if useXop then this.IsMtomMessage <- true
        attachments.Add(contentID, content)
    member _.GetAttachment(href: string) =
        if href.StartsWith("cid:") then
            let contentID = href.Substring(4)
            match attachments.TryGetValue(contentID) with
            | true, value -> value
            | _ -> null;
        else failwith $"Invalid multipart content reference: `%s{href}`."

type internal DeserializerDelegate = delegate of XmlReader * SerializerContext -> obj
type internal SerializerDelegate = delegate of XmlWriter * obj * SerializerContext -> unit
type internal OperationSerializerDelegate = delegate of XmlWriter * obj[] * SerializerContext -> unit

type internal MethodPartMap = {
    IsEncoded: bool
    IsMultipart: bool
    Accessor: XmlQualifiedName option
}

type internal MethodMap = {
    Deserializer: DeserializerDelegate
    Serializer: OperationSerializerDelegate
    Request: MethodPartMap
    Response: MethodPartMap
    ServiceCode: string
    ServiceVersion: string option
    Namespaces: string list
    RequiredHeaders: IDictionary<string, string[]>
}

[<Interface>]
type IXRoadRequest =
    abstract Save: Stream -> unit
    abstract HttpWebRequest: HttpWebRequest with get

[<Interface>]
type IXRoadResponse =
    abstract Save: Stream -> unit

type RequestReadyEventArgs(request: IXRoadRequest, header: XRoadHeader, requestId: string, serviceCode: string, serviceVersion: string) =
    inherit EventArgs()
    member val Request = request with get
    member val RequestId = requestId with get
    member val ServiceCode = serviceCode with get
    member val ServiceVersion = serviceVersion with get
    member val Header = header with get

type ResponseReadyEventArgs(response: IXRoadResponse, header: XRoadHeader, requestId: string, serviceCode: string, serviceVersion: string) =
    inherit EventArgs()
    member val Response = response with get
    member val RequestId = requestId with get
    member val ServiceCode = serviceCode with get
    member val ServiceVersion = serviceVersion with get
    member val Header = header with get

type RequestReadyEventHandler = delegate of obj * RequestReadyEventArgs -> unit
type ResponseReadyEventHandler = delegate of obj * ResponseReadyEventArgs -> unit

[<AbstractClass>]
type AbstractEndpointDeclaration (uri: Uri) =
    let requestEvent = Event<RequestReadyEventHandler, RequestReadyEventArgs>()
    let responseEvent = Event<ResponseReadyEventHandler, ResponseReadyEventArgs>()
    let systemTimeZone = DateTimeZoneProviders.Tzdb.GetSystemDefault()

    member val AcceptedServerCertificate = Unchecked.defaultof<X509Certificate> with get, set
    member val AuthenticationCertificates = ResizeArray<X509Certificate>() with get
    member val DefaultOffset = systemTimeZone.GetUtcOffset(SystemClock.Instance.GetCurrentInstant()) with get, set
    member val Uri = uri with get

    [<CLIEvent>]
    member _.RequestReady = requestEvent.Publish

    [<CLIEvent>]
    member _.ResponseReady = responseEvent.Publish

    member internal this.TriggerRequestReady args = requestEvent.Trigger(this, args)
    member internal this.TriggerResponseReady args = responseEvent.Trigger(this, args)

type MultipartResponse<'TBody> (body: 'TBody, parts: BinaryContent seq) =
    member val Body = body with get
    member val Parts = parts |> Seq.toArray with get

module internal Extensions =
    let readBytes (stream: Stream) =
        use buffer = new MemoryStream()
        stream.CopyTo(buffer)
        buffer.ToArray()

    type XmlReader with
        member this.ReadXsiNullAttribute() =
            let nilValue = (this.GetAttribute("nil", XmlNamespace.Xsi) |> Option.ofObj |> Option.defaultValue "").ToLower()
            nilValue.Equals("1") || nilValue.Equals("true")

        member this.ReadXsiTypeAttribute() =
            match this.GetAttribute("type", XmlNamespace.Xsi) with
            | null -> null
            | typeValue ->
                let qualifiedName = typeValue.Split([| ':' |], 2)
                let nsprefix, nm =
                    match qualifiedName with
                    | [| nm |] -> "", nm
                    | [| nsprefix; nm |] -> nsprefix, nm
                    | _ -> failwith "never"
                let ns = this.LookupNamespace(nsprefix)
                XmlQualifiedName(nm, ns)

        member _.IsQualifiedTypeName(qualifiedName: XmlQualifiedName, nm: string, ns: string, isAnonymous, isDefault) =
            if qualifiedName |> isNull then isAnonymous || isDefault else qualifiedName.Name.Equals(nm) && qualifiedName.Namespace.Equals(ns)

        member this.ReadToNextElement(name, ns, depth, allowContent) =
            while this.Depth > depth do
                if this.NodeType = XmlNodeType.Element && this.Depth = depth + 1 && not allowContent then
                    let namespaceValue = match ns with "" -> "" | n -> $"%s{n}:"
                    failwith $"Expected end element of type `%s{namespaceValue}%s{name}`, but element `%s{this.LocalName}` was found instead."
                this.Read() |> ignore
            if this.Depth = depth && (this.IsEmptyElement || this.NodeType = XmlNodeType.Element) then
                this.Read() |> ignore

        member this.FindNextStartElement(depth) =
            let rec findNextStartElement () =
                if this.Depth < depth then false
                elif this.Depth = depth && this.NodeType = XmlNodeType.Element then true
                else this.Read() |> ignore; findNextStartElement()
            findNextStartElement()

        member this.IsMatchingElement(name: string, ns: string) =
            name.Equals(this.LocalName) && ns.Equals(this.NamespaceURI)

        member this.MoveToElement(depth, name, ns) =
            while this.Depth < depth && this.Read() do ()
            let isElement () = this.Depth = depth && this.NodeType = XmlNodeType.Element && (name |> isNull || (this.LocalName = name && this.NamespaceURI = ns))
            let rec findElement () =
                if isElement() then true
                elif this.Read() then
                    if this.Depth < depth then false
                    else findElement()
                else false
            isElement() || findElement()

        member this.GetSafeName() =
            if this.NamespaceURI = "" then this.LocalName else $"%s{this.NamespaceURI}:%s{this.LocalName}"

type internal MimePart = {
    ContentId: string option
    ContentTypeHeader: string option
    Bytes: byte[]
}

module internal MimeHeader =
    open System.Text

    // MIME allows comments and whitespace between tokens, including around '='.
    // Keep quoted strings and bracketed domain literals in content IDs intact.
    let private fields field (value: string) =
        let fields = ResizeArray<string>()
        let output = StringBuilder(value.Length)
        let mutable comments = 0
        let mutable closing = None
        let mutable escaped = false
        let mutable space = false
        let separator (c: char) = "/;=<>@.".IndexOf(c) >= 0
        let append c =
            if space && output.Length > 0 && not (separator c || separator output[output.Length - 1]) then
                output.Append(' ') |> ignore
            space <- false
            output.Append(c) |> ignore
        for c in value do
            if escaped then
                if closing.IsSome then append c
                escaped <- false
            elif c = '\\' && (closing.IsSome || comments > 0) then
                if closing.IsSome then append c
                escaped <- true
            elif closing.IsSome then
                if closing = Some c then closing <- None
                append c
            elif comments = 0 && (c = '"' || c = '[') then
                closing <- Some (if c = '[' then ']' else '"')
                append c
            elif c = '(' then
                comments <- comments + 1
                space <- true
            elif c = ')' then
                if comments = 0 then invalidOp $"Invalid {field}."
                comments <- comments - 1
            elif comments = 0 then
                match c with
                | ' ' | '\t' -> space <- true
                | ';' ->
                    fields.Add(output.ToString())
                    output.Clear() |> ignore
                | _ -> append c
        if closing.IsSome || comments <> 0 then invalidOp $"Invalid {field}."
        fields.Add(output.ToString())
        fields

    let private single field value =
        let values = fields field value
        if values.Count <> 1 then invalidOp $"Invalid {field}."
        values[0]

    let transferEncoding value = (single "content transfer encoding" value).ToLowerInvariant()

    let contentId value =
        let token = single "content ID" value
        let id =
            if token.StartsWith("<") && token.EndsWith(">") then token.Substring(1, token.Length - 2)
            else token
        if String.IsNullOrWhiteSpace(id) then invalidOp "Invalid content ID."
        id

    let contentType value =
        let parts = fields "content type" value
        // Legacy servers send unquoted parameters such as type=text/xml and start=<root>.
        for i = 1 to parts.Count - 1 do
            match parts[i].Split([| '=' |], 2) with
            | [| key; raw |] when raw <> "" && not (raw.Contains("\"")) ->
                match key.ToLowerInvariant() with
                | "type" | "start" | "start-info" | "boundary" -> parts[i] <- $"{key}=\"{raw}\""
                | _ -> ()
            | _ -> ()
        // Duplicate parameters can expose the key. Framework's parser also indexes
        // past the end of the string when the subtype is missing (e.g. "text/").
        try Mime.ContentType(String.concat ";" parts)
        with
        | :? FormatException | :? ArgumentException | :? IndexOutOfRangeException ->
            invalidOp "Invalid content type."

module internal MimeXml =
    open System.Text

    // UTF-32LE and UTF-16LE share the first two bytes of their BOM.
    let private unicodeEncodings =
        [ Encoding.UTF32; UTF32Encoding(true, true); Encoding.Unicode; Encoding.BigEndianUnicode; Encoding.UTF8 ]
    let private signatures = unicodeEncodings |> List.map (fun encoding -> encoding.GetPreamble(), encoding.WebName)
    let private declarations = unicodeEncodings |> List.map _.GetBytes("<?xml")

    let private startsWith (bytes: byte[]) (prefix: byte[]) =
        let rec matches i = i = prefix.Length || (prefix[i] = bytes[i] && matches (i + 1))
        bytes.Length >= prefix.Length && matches 0

    let private declaredCharset part =
        if declarations |> List.exists (startsWith part.Bytes) then
            // Read only the declaration. Re-serializing XML would change the returned WSDL.
            use stream = new MemoryStream(part.Bytes, false)
            use reader = XmlReader.Create(stream, XmlReaderSettings(XmlResolver = null))
            if reader.Read() && reader.NodeType = XmlNodeType.XmlDeclaration then
                reader.GetAttribute("encoding") |> strToOption
            else None
        else None

    // RFC 7303: the BOM takes precedence over the MIME charset, then the XML declaration.
    let private charset part =
        let mimeCharset =
            part.ContentTypeHeader
            |> Option.bind (fun header -> (MimeHeader.contentType header).CharSet |> strToOption)
        match signatures |> List.tryFind (fun (prefix, _) -> startsWith part.Bytes prefix) with
        | Some (prefix, name) -> name, prefix.Length
        | None ->
            let name = mimeCharset |> Option.orElseWith (fun () -> declaredCharset part)
            defaultArg name "utf-8", 0

    let readText part =
        try
            let name, offset = charset part
            let encoding = Encoding.GetEncoding(name, EncoderFallback.ExceptionFallback, DecoderFallback.ExceptionFallback)
            encoding.GetString(part.Bytes, offset, part.Bytes.Length - offset)
        with
        | :? ArgumentException | :? NotSupportedException ->
            invalidOp "Invalid XML character encoding."

module internal MultipartMessage =
    open System.Text

    let private multipartInfo (contentType: string) =
        if String.IsNullOrWhiteSpace(contentType) then None
        else
            let mime = MimeHeader.contentType contentType
            if mime.MediaType.Equals("multipart/related", StringComparison.OrdinalIgnoreCase) then
                let start = Option.ofObj mime.Parameters["start"] |> Option.map MimeHeader.contentId
                strToOption mime.Boundary |> Option.map (fun boundary -> boundary, start)
            else None

    let isMultipartRelated contentType = multipartInfo contentType |> Option.isSome

    let private decodeQuotedPrintable (body: byte[]) offset (count: int) =
        let hex value =
            let digit = char value
            if not (Uri.IsHexDigit digit) then failwith "Invalid quoted-printable escape."
            Uri.FromHex digit
        use decoded = new MemoryStream(count)
        let limit = offset + count
        let mutable start = offset
        while start < limit do
            let mutable finish = start
            while finish < limit && (body[finish] <> 13uy || finish + 1 >= limit || body[finish + 1] <> 10uy) do
                finish <- finish + 1
            // Remove transport padding before checking for a soft line break (RFC 2045 §6.7).
            let mutable stop = finish
            while stop > start && (body[stop - 1] = 32uy || body[stop - 1] = 9uy) do
                stop <- stop - 1
            let soft = finish < limit && stop > start && body[stop - 1] = byte '='
            if soft then stop <- stop - 1
            let mutable i = start
            while i < stop do
                if body[i] = byte '=' then
                    if stop - i < 3 then failwith "Invalid quoted-printable escape."
                    decoded.WriteByte(byte (hex body[i + 1] * 16 + hex body[i + 2]))
                    i <- i + 3
                else
                    decoded.WriteByte(body[i])
                    i <- i + 1
            if not soft && finish < limit then decoded.Write(body, finish, 2)
            start <- finish + 2
        decoded.ToArray()

    let private decode (headers: Map<string, string>) (body: byte[]) offset count =
        match headers |> Map.tryFind "content-transfer-encoding" |> Option.map MimeHeader.transferEncoding with
        | Some "base64" -> Convert.FromBase64String(Encoding.ASCII.GetString(body, offset, count))
        | Some "quoted-printable" -> decodeQuotedPrintable body offset count
        | Some ("7bit" | "8bit" | "binary") | None -> Array.sub body offset count
        | Some _ -> invalidOp "Invalid content transfer encoding."

    // Locate MIME lines by byte offset. Only headers and delimiters are text.
    let private splitParts boundary (body: byte[]) =
        let marker = "--" + boundary
        let closing = marker + "--"
        let rec lineEnd offset =
            if offset >= body.Length then failwith "Unexpected end of multipart message."
            let cr = Array.IndexOf(body, 13uy, offset)
            if cr < 0 || cr + 1 = body.Length then body.Length, body.Length
            elif body[cr + 1] = 10uy then cr, cr + 2
            else lineEnd (cr + 1)

        let rec findBoundary offset =
            let finish, next = lineEnd offset
            if finish - offset >= marker.Length && body[offset] = 45uy && body[offset + 1] = 45uy then
                let line = Encoding.ASCII.GetString(body, offset, finish - offset).TrimEnd(' ', '\t')
                if line = marker then offset, next, false
                elif line = closing then offset, next, true
                else findBoundary next
            else findBoundary next

        let rec readHeaders offset headers =
            let finish, next = lineEnd offset
            if finish = offset then headers, next
            else
                // Unfold continuation lines before interpreting the field value.
                let rec unfold (field: StringBuilder) next =
                    if next < body.Length && (body[next] = 32uy || body[next] = 9uy) then
                        let finish, following = lineEnd next
                        unfold (field.Append(Encoding.ASCII.GetString(body, next, finish - next))) following
                    else field.ToString(), next
                let line, next = unfold (StringBuilder(Encoding.ASCII.GetString(body, offset, finish - offset))) next
                match line.Split([| ':' |], 2) with
                | [| key; value |] ->
                    match key.Trim().ToLowerInvariant() with
                    | ("content-id" | "content-type" | "content-transfer-encoding") as field ->
                        if Map.containsKey field headers then invalidOp "Duplicate MIME header."
                        readHeaders next (Map.add field (value.Trim()) headers)
                    | _ -> readHeaders next headers
                | _ -> readHeaders next headers

        let rec readPart offset parts =
            let headers, start = readHeaders offset Map.empty
            let finish, next, last = findBoundary start
            let contentId = headers |> Map.tryFind "content-id" |> Option.map MimeHeader.contentId
            // Only the CRLF immediately before the boundary belongs to the delimiter.
            let bytes = decode headers body start (max 0 (finish - start - 2))
            let part = { ContentId = contentId; ContentTypeHeader = Map.tryFind "content-type" headers; Bytes = bytes }
            let parts = part :: parts
            if last then List.rev parts else readPart next parts

        let _, start, last = findBoundary 0
        if last then [] else readPart start []

    let readParts contentType (body: byte[]) =
        match multipartInfo contentType with
        | Some(boundaryMarker, start) ->
            let parts = splitParts boundaryMarker body
            match start, parts with
            | None, root :: rest -> root, rest
            | None, [] -> failwith "Empty multipart content."
            | Some _, _ ->
                match parts |> List.partition (fun part -> part.ContentId = start) with
                | [root], rest -> root, rest
                | _ -> failwith "Expected one multipart root matching the start parameter."
        | None -> { ContentId = None; ContentTypeHeader = strToOption contentType; Bytes = body }, []

    let read contentType body =
        let root, parts = readParts contentType body
        root, parts |> List.map (fun part ->
            match part.ContentId with
            | Some id -> BinaryContent.Create(id, part.Bytes)
            | None -> failwith "Missing attachment Content-ID.")

module OptionalHelpers =
    let tryGetValue<'t> (expectedId: int) (id: int) (value: obj) =
        if expectedId = id then Optional.Option.Some<'t>(unbox value) else Optional.Option.None<'t>()
