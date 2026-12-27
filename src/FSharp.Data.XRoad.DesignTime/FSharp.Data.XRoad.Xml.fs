[<RequireQualifiedAccess>]
module internal FSharp.Data.XRoad.Xml

open System.Xml.Linq

/// Only display a name in a diagnostic if it is an XML local name.
let diagnosticName (value: string) =
    try System.Xml.XmlConvert.VerifyNCName(value)
    with :? System.Xml.XmlException | :? System.ArgumentException -> "(invalid name)"

/// Only include the namespace if it is a bare HTTP origin. Paths can contain session tokens.
let diagnosticXName (name: XName) =
    match System.Uri.TryCreate(name.NamespaceName, System.UriKind.Absolute) with
    | true, uri when uri.Scheme = "http" || uri.Scheme = "https" ->
        let origin = uri.GetComponents(System.UriComponents.SchemeAndServer, System.UriFormat.UriEscaped)
        if name.NamespaceName = origin || name.NamespaceName = origin + "/" then name.ToString()
        else name.LocalName
    | _ -> name.LocalName

/// Extracts optional attribute value from current element.
/// Returns None if attribute is missing.
let attr (name: XName) (element: XElement) =
    match element.Attribute(name) with
    | null -> None
    | attr -> Some attr.Value

/// Extracts optional attribute value from current element.
/// Return default value if attribute is missing.
let attrOrDefault name value element =
    element |> attr name |> Option.defaultValue value

/// Check if given node is constrained to use qualified form.
/// Returns true if node requires qualified name.
let isQualified attrName node =
    match node |> attrOrDefault attrName "unqualified" with
    | "qualified" -> true
    | "unqualified" -> false
    | _ -> failwith $"Attribute `{attrName.LocalName}` must be `qualified` or `unqualified`."

/// Extracts value of required attribute from current element.
/// When attribute is not found, exception is thrown.
let reqAttr (name: XName) (element: XElement) =
    match element.Attribute name with
    | null -> failwith $"Element `{element.Name.LocalName}` requires attribute `{name.LocalName}`."
    | attr -> attr.Value

let resolvePrefix (element: XElement) prefix =
    match element.GetNamespaceOfPrefix(prefix) with
    | null -> failwith $"The qualified name on `{element.Name.LocalName}` uses an undeclared prefix."
    | ns -> ns.NamespaceName

let parseXNameWithDefault (defaultNamespace: XNamespace) (element: XElement) (qualifiedName: string) =
    match qualifiedName.Split(':') with
    | [| name |] -> defaultNamespace + name
    | [| prefix; name |] when prefix <> "" -> XName.Get(name, resolvePrefix element prefix)
    | _ -> failwith $"Invalid qualified name on `{element.Name.LocalName}`."

/// Parse qualified name from given string.
let parseXName (element: XElement) =
    parseXNameWithDefault (element.GetDefaultNamespace()) element
