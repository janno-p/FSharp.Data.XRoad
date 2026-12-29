module internal FSharp.Data.XRoad.Schema

open FSharp.Data.XRoad.Wsdl
open System
open System.Collections.Generic
open System.Globalization
open System.Xml.Linq

module XsdTypes =
    let anyType = XName.Get("anyType", XmlNamespace.Xsd)

/// General function for reading typed values from attributes with unqualified name.
let readValue fparse name defValue node =
    match node |> Xml.attr (XName.Get(name)) with
    | Some value ->
        try fparse value
        with :? FormatException | :? OverflowException ->
            failwith $"Invalid `{name}` attribute on `{node.Name.LocalName}`."
    | _ -> defValue

/// Extract numerical bound limits from current element.
let readBoundsValue name node =
    readValue (function "unbounded" -> UInt32.MaxValue | value -> UInt32.Parse(value)) name 1u node

/// Read minOccurs value from current element, use default value 1 if attribute is missing.
let readMinOccurs: XElement -> uint32 = readBoundsValue "minOccurs"

/// Read maxOccurs value from current element, use default value 1 if attribute is missing.
let readMaxOccurs: XElement -> uint32 = readBoundsValue "maxOccurs"

/// Read boolean value from attribute.
let readBoolean name node = readValue Boolean.Parse name false node

/// Read integer value from attribute.
let readInt name node = readValue Int32.Parse name 0 node

/// Read attribute contents as decimal value.
let readDecimal name node = readValue (fun x -> Decimal.Parse(x, CultureInfo.InvariantCulture)) name 0m node

/// Read boolean value which identifies if attribute is nillable.
let readNillable: XElement -> bool = readBoolean "nillable"

/// Helper method for parsing to notify about erroneous schema element definitions.
let notExpectedIn containerName (node: XElement) =
    failwith $"Unexpected element `{node.Name.LocalName}` inside `{containerName}`."

/// Helper method for parsing to notify about schema element definition constructs which are not yet supported.
let notImplementedIn containerName (node: XElement) =
    failwith $"Unsupported element `{node.Name.LocalName}` inside `{containerName}`."

/// Describes attribute usage.
type AttributeUse =
    | Optional
    | Prohibited
    | Required
    with
        static member FromNode(node) =
            match node |> Xml.attrOrDefault (XName.Get("use")) "optional" with
            | "optional" -> Optional
            | "prohibited" -> Prohibited
            | "required" -> Required
            | _ -> failwith "Attribute `use` must be `optional`, `prohibited` or `required`."

type WhiteSpaceHandling =
    | Collapse
    | Preserve
    | Replace

module WhiteSpaceHandling =
    let parse node =
        match node |> Xml.attr (XName.Get("value")) with
        | Some "collapse" -> Collapse
        | Some "preserve" -> Preserve
        | Some "replace" -> Replace
        | _ -> failwith "Restriction `whiteSpace` must have value `collapse`, `preserve` or `replace`."

// Dictionary.Add can include the entire namespace URI in its duplicate-key exception.
let private addDefinition (definitions: IDictionary<XName, 'T>) name definition =
    if definitions.ContainsKey(name) then
        invalidOp $"Duplicate XML schema definition `{name.LocalName}`."
    definitions.Add(name, definition)

// XML Schema's anyURI type collapses XML whitespace, including character references.
let private schemaUriAttribute name node =
    node |> Xml.attr (XName.Get(name))
    |> Option.map (fun value ->
        value.Split([| ' '; '\t'; '\r'; '\n' |], StringSplitOptions.RemoveEmptyEntries)
        |> String.concat " ")

type SimpleTypeDefinition =
    | TypeSpec of SimpleTypeSpec
    | TypeRef of XName

/// default = xs:string
/// fixed = xs:string
/// id = xs:ID
and GlobalAttributeDefinition =
    {
        Annotation : Annotation option
        /// name = xs:NCName
        Name : string
        Namespace : string
        /// type = xs:QName
        Type : SimpleTypeDefinition
        /// {any attributes with non-schema namespace}
        ArrayType: (XName * int) option // Used for SOAP-encoded array-s.
    }

/// abstract = xs:boolean : "false"
/// block = ( "#all" | list of ( "extension" | "restriction" | "substitution" ) )
/// default = xs:string
/// final = ( "#all" | list of ( "extension" | "restriction" ) )
/// fixed = xs:string
/// id = xs:ID
/// substitutionGroup = xs:QName
and GlobalElementDefinition =
    {
        Annotation : Annotation option
        /// nillable = xs:boolean : "false"
        IsNillable : bool
        /// name = xs:NCName
        Name : string
        Namespace : string
        /// type = xs:QName
        Type : SchemaTypeDefinition
        /// {any attributes with non-schema namespace}
        ExpectedContentTypes: string option
    }
    static member FromNode (node, schema : SchemaNode, typ : SchemaTypeDefinition) : GlobalElementDefinition =
        {
            Annotation = None
            IsNillable = readNillable node
            Name = node |> Xml.reqAttr (XName.Get("name"))
            Namespace = schema.TargetNamespace.NamespaceName
            Type = typ
            ExpectedContentTypes = node |> Xml.attr (XName.Get("expectedContentTypes", XmlNamespace.Xmime))
        }

and ElementDefinitionSource =
    | GlobalElement of
        /// ref = xs:QName
        ref : XName
    | LocalElement of
        /// name = xs:NCName
        name : string *
        /// form = ( "qualified" | "unqualified" )
        ns : string option *
        /// type = xs:QName
        typ : SchemaTypeDefinition

/// block = ( "#all" | list of ( "extension" | "restriction" | "substitution" ) )
/// default = xs:string
/// fixed = xs:string
/// id = xs:ID
and ElementDefinition =
    {
        Annotation : Annotation option
        DefinitionSource : ElementDefinitionSource
        /// nillable = xs:boolean : "false"
        IsNillable : bool
        /// maxOccurs = ( "0" | "1" ) : "1"
        MaxOccurs : uint32
        /// minOccurs = ( "0" | "1" ) : "1"
        MinOccurs : uint32
        /// {any attributes with non-schema namespace}
        ExpectedContentTypes: string option
    }
    static member FromNode (node, definitionSource) =
        {
            Annotation = None
            IsNillable = readNillable node
            MaxOccurs = readMaxOccurs node
            MinOccurs = readMinOccurs node
            DefinitionSource = definitionSource
            ExpectedContentTypes = node |> Xml.attr (XName.Get("expectedContentTypes", XmlNamespace.Xmime))
        }

and AttributeDefinitionSource =
    | GlobalAttribute of
        /// ref = xs:QName
        ref : XName
    | LocalAttribute of
        /// name = xs:NCName
        name : string *
        /// form = ( "qualified" | "unqualified" )
        ns : string option *
        /// type = xs:QName
        typ : SimpleTypeDefinition

/// default = xs:string
/// fixed = xs:string
/// id = xs:ID
and AttributeDefinition =
    {
        Annotation : Annotation option
        DefinitionSource : AttributeDefinitionSource
        /// use = ( "prohibited" | "optional" | "required" ) : "optional"
        Use: AttributeUse
        /// {any attributes with non-schema namespace}
        ArrayType: (XName * int) option // Used for SOAP-encoded array-s.
    }

/// Schema can give definitions simpleType or complexType; EmptyType is used when type information is not present.
and SchemaTypeDefinition =
    | ComplexType of ComplexTypeSpec
    | SimpleType of SimpleTypeSpec
    | SchemaTypeRef of XName

/// Wraps complex type definition.
and ComplexTypeSpec =
    { Annotation: Annotation option
      IsAbstract: bool
      Content: ComplexTypeContent }

/// Simple types can restrict existing simple types or combine existing simple types to list and unions.
and SimpleTypeSpec =
    | Restriction of SimpleTypeRestrictionSpec * Annotation option
    | ListDef
    | Union of UnionSpec

/// Wraps `complexType` node content definition.
and ComplexTypeContent =
    | Empty
    | SimpleContent of SimpleContentSpec
    | ComplexContent of ComplexContentSpec
    | Particle of ComplexTypeContentSpec

/// Describes other simpleType definition to restrict and wraps the definition of restrictions.
and SimpleTypeRestrictionSpec =
    { Base: XName
      SimpleType: SimpleTypeSpec option
      Content: RestrictionContent list }

/// Wraps `union` node definition (types included in union).
and UnionSpec =
    { MemberTypeNames: XName list
      MemberTypes: SimpleTypeSpec list }

/// Complex type `simpleContent` either restricts or extends existing simple types.
and SimpleContentSpec =
    | Restriction of SimpleContentRestrictionSpec
    | Extension of ExtensionSpec

/// Complex type `complexContent` either restricts or extends existing types.
and ComplexContentSpec =
    | Restriction of ComplexContentRestrictionSpec
    | Extension of ExtensionSpec

/// Complex type content defines elements and attributes that are allowed in that type.
and ComplexTypeContentSpec =
    { Content: ComplexTypeParticle option
      Attributes: AttributeDefinition list
      AttributeGroups: AttributeGroupSpec list }

/// Various options to restrict simple type definitions.
and RestrictionContent =
    | MinExclusive of decimal
    | MinInclusive of decimal
    | MaxExclusive of decimal
    | MaxInclusive of decimal
    | TotalDigits of int
    | FractionDigits of int
    | Length of int
    | MinLength of int
    | MaxLength of int
    | Enumeration of string
    | WhiteSpace of WhiteSpaceHandling
    | Pattern of string

/// Simple content restriction defines simple type to restrict and restrictions to apply on that type.
and SimpleContentRestrictionSpec =
    { Base: XName
      SimpleType: SimpleTypeSpec option
      Content: RestrictionContent list
      Attributes: AttributeDefinition list }

/// Extension identifies type to extend and gives definition for extension.
and ExtensionSpec =
    { Base: XName
      Content: ComplexTypeContentSpec }

/// Complex content restriction identifies type to restrict and gives definition for restrictions.
and ComplexContentRestrictionSpec =
    { Base: XName
      Content: ComplexTypeContentSpec }

/// Complex type can define its content by referencing global group definitions, list of possible elements,
/// alternative combinations of elements, or element sequences.
and ComplexTypeParticle =
    | Group
    | All of AllSpec
    | Choice of ParticleSpec
    | Sequence of ParticleSpec

/// Elements defined in `all` node can appear in any order.
and AllSpec =
    { MinOccurs: uint32
      MaxOccurs: uint32
      Elements: ElementDefinition list }

/// Defines alternatives for current choice or sequence.
and ParticleSpec =
    { Annotation: string option
      MaxOccurs: uint32
      MinOccurs: uint32
      Content: ParticleContent list }

/// Single choice alternative or sequence can contain `any` node to mark acceptance of any element; sub-choice nodes;
/// concrete element definitions; references to predefined element groups; or element sequences.
and ParticleContent =
    | Any
    | Choice of ParticleSpec
    | Element of ElementDefinition
    | Group of ElementGroupSpec
    | Sequence of ParticleSpec

/// Wrap multiple attribute definitions into predefined group.
and AttributeGroupSpec =
    { Annotation: string
      Attributes: AttributeDefinition list
      AttributeGroups: AttributeGroupSpec list
      AllowAny: bool }

and ElementGroupContent =
    | All of AllSpec
    | Choice of ParticleSpec
    | Sequence of ParticleSpec

and ElementGroupSpec = {
    Annotation: Annotation option
    MaxOccurs: uint32
    MinOccurs: uint32
    Content: ElementGroupContent option
}

/// Documentation info extracted from service descriptions.
and Annotation = { AppInfo: XElement list }

/// Root type to hold definition for entire type schema.
and SchemaNode =
    { QualifiedAttributes: bool
      QualifiedElements: bool
      TargetNamespace: XNamespace
      Attributes: IDictionary<XName,GlobalAttributeDefinition>
      Elements: IDictionary<XName,GlobalElementDefinition>
      Types: IDictionary<XName,Choice<ComplexTypeSpec, SimpleTypeSpec>>
      AttributeGroups: IDictionary<XName,AttributeGroupSpec>
      ElementGroups: IDictionary<XName,ElementGroupSpec>}
    /// Merge schema node with another defining same namespace.
    member this.Merge(other: SchemaNode) =
        // Local declarations already carry the qualification resolved in their own schema.
        let merge target source =
            for KeyValue(name, definition) in source do
                addDefinition target name definition
        merge this.Attributes other.Attributes
        merge this.Elements other.Elements
        merge this.Types other.Types
        merge this.AttributeGroups other.AttributeGroups
        merge this.ElementGroups other.ElementGroups
    /// Initializes empty SchemaNode from given `schema` node.
    static member FromNode(node) =
        { QualifiedAttributes = node |> Xml.isQualified (XName.Get("attributeFormDefault"))
          QualifiedElements = node |> Xml.isQualified (XName.Get("elementFormDefault"))
          TargetNamespace = XNamespace.Get(node |> schemaUriAttribute "targetNamespace" |> Option.defaultValue "")
          Attributes = Dictionary<_,_>()
          Elements = Dictionary<_,_>()
          Types = Dictionary<_,_>()
          AttributeGroups = Dictionary<_,_>()
          ElementGroups = Dictionary<_,_>() }

module Parser =
    /// Keeps internal state of parsing for current node.
    type private State =
        | Begin
        | Header
        | Annotation
        | Content
        | Particle
        | Attribute
        | AnyAttribute
        | TypeSpec
        | Other

    /// Extracts documentation from annotation element definition.
    let private parseAnnotation (parentNode: XElement): Annotation option =
        match parentNode.Element(XName.Get("annotation", XmlNamespace.Xsd)) with
        | null -> None
        | node ->
            match node.Elements(XName.Get("appinfo", XmlNamespace.Xsd)) |> List.ofSeq with
            | [] -> None
            | elements -> Some({ AppInfo = elements })

    let private parseQualifiedNamespace (ns : string) (defaultQualified : bool) (node : XElement) =
        if node |> Xml.attr (XName.Get("form")) |> Option.map ((=) "qualified") |> Option.defaultValue defaultQualified then
            Some(ns)
        else
            None

    /// Extracts complexType specification from schema definition.
    let rec private parseComplexType (schema: SchemaNode) (node: XElement): ComplexTypeSpec =
        let parseChildElements() =
            node.Elements()
            |> Seq.fold (fun (state, spec) node ->
                match node, state with
                | Xsd "annotation", Begin ->
                    Annotation, spec
                | Xsd "simpleContent", (Begin | Annotation) ->
                    Content, Some(SimpleContent(parseSimpleContent schema node))
                | Xsd "complexContent", (Begin | Annotation) ->
                    Content, Some(ComplexContent(parseComplexContent schema node))
                | Xsd "choice", (Begin | Annotation) ->
                    Particle, Some(ComplexTypeContent.Particle({ Content = Some(ComplexTypeParticle.Choice(parseChoice schema node)); Attributes = []; AttributeGroups = [] }))
                | Xsd "group", (Begin | Annotation) ->
                    Particle, node |> notImplementedIn "complexType"
                | Xsd "sequence", (Begin | Annotation) ->
                    Particle, Some(ComplexTypeContent.Particle({ Content = Some(ComplexTypeParticle.Sequence(parseSequence schema node)); Attributes = []; AttributeGroups = [] }))
                | Xsd "all", (Begin | Annotation) ->
                    Particle, Some(ComplexTypeContent.Particle({ Content = Some(ComplexTypeParticle.All(parseAll schema node)); Attributes = []; AttributeGroups = [] }))
                | Xsd "attribute", (Begin | Annotation | Particle | Attribute) ->
                    let attribute = parseAttribute schema node
                    let content = match spec with
                                  | Some(ComplexTypeContent.Particle(content)) -> { content with Attributes = content.Attributes @ [attribute] }
                                  | None -> { Content = None; Attributes = [attribute]; AttributeGroups = [] }
                                  | _ -> node |> notExpectedIn "complexType"
                    Attribute, Some(ComplexTypeContent.Particle(content))
                | Xsd "attributeGroup", (Begin | Annotation | Particle | Attribute) ->
                    let attributeGroup = parseAttributeGroup schema node
                    let content = match spec with
                                  | Some(ComplexTypeContent.Particle(content)) -> { content with AttributeGroups = content.AttributeGroups @ [attributeGroup] }
                                  | None -> { Content = None; Attributes = []; AttributeGroups = [attributeGroup] }
                                  | _ -> node |> notExpectedIn "complexType"
                    Attribute, Some(ComplexTypeContent.Particle(content))
                | Xsd "anyAttribute", (Begin | Annotation | Particle | Attribute) ->
                    Attribute, node |> notImplementedIn "complexType"
                | _ ->
                    node |> notExpectedIn "complexType"
                ) (Begin, None)
                |> snd
                |> Option.defaultValue Empty
        { IsAbstract = node |> readBoolean "abstract"; Content = parseChildElements(); Annotation = parseAnnotation(node) }

    /// Extracts complexType-s simpleContent element specification from schema definition.
    and private parseSimpleContent (schema: SchemaNode) (node: XElement): SimpleContentSpec =
        let content =
            node.Elements()
            |> Seq.fold (fun (state, spec) node ->
                match node, state with
                | Xsd "annotation", Begin ->
                    Annotation, spec
                | Xsd "restriction", (Begin | Annotation) ->
                    Content, Some(SimpleContentSpec.Restriction(parseSimpleContentRestriction node))
                | Xsd "extension", (Begin | Annotation) ->
                    Content, Some(SimpleContentSpec.Extension(parseExtension schema node))
                | _ -> node |> notExpectedIn "simpleContent"
                ) (Begin, None)
            |> snd
        match content with
        | Some content -> content
        | _ -> failwith "Element simpleContent is expected to contain either restriction or extension element."

    /// Extracts complexType-s complexContent element specification from schema definition.
    and private parseComplexContent (schema: SchemaNode) (node: XElement): ComplexContentSpec =
        let content =
            node.Elements()
            |> Seq.fold (fun (state, spec: ComplexContentSpec option) node ->
                match node, state with
                | Xsd "annotation", Begin ->
                    Annotation, spec
                | Xsd "restriction", (Begin | Annotation) ->
                    Content, Some(Restriction(parseComplexContentRestriction schema node))
                | Xsd "extension", (Begin | Annotation) ->
                    Content, Some(Extension(parseExtension schema node))
                | _ -> node |> notExpectedIn "complexContent")
                (Begin, None)
            |> snd
        match content with
        | Some content -> content
        | _ -> failwith "Element complexContent is expected to contain either restriction or extension element."

    /// Extracts choice or sequence element specification from schema definition.
    and private parseParticle (schema: SchemaNode) particleName (node: XElement): ParticleSpec =
        node.Elements()
        |> Seq.fold (fun (state, spec: ParticleSpec) node ->
            match node, state with
            | Xsd "annotation", Begin ->
                Annotation, { spec with Annotation = Some(node.Value) }
            | Xsd "any", _ ->
                Content, { spec with Content = spec.Content @ [Any] }
            | Xsd "choice", _ ->
                Content, { spec with Content = spec.Content @ [ParticleContent.Choice(parseChoice schema node)] }
            | Xsd "element", _ ->
                Content, { spec with Content = spec.Content @ [Element(parseElement schema node)] }
            | Xsd "group", _ ->
                match node |> Xml.attr (XName.Get "ref") with
                | Some ref ->
                    let name = Xml.parseXName node ref
                    match schema.ElementGroups.TryGetValue(name) with
                    | true, eg -> Content, { spec with Content = spec.Content @ [Group eg] }
                    | _ -> failwith $"Global group `{name.LocalName}` was not found."
                | None ->
                    Content, { spec with Content = spec.Content @ [Group(parseElementGroup schema node)] }
            | Xsd "sequence", _ ->
                Content, { spec with Content = spec.Content @ [ParticleContent.Sequence(parseSequence schema node)] }
            | _ -> node |> notExpectedIn particleName
            ) (Begin, { Annotation = None
                        MaxOccurs = readMaxOccurs node
                        MinOccurs = readMinOccurs node
                        Content = [] })
        |> snd

    and private parseChoice (schema: SchemaNode) node = parseParticle schema "choice" node
    and private parseSequence (schema: SchemaNode) node = parseParticle schema "sequence" node

    /// Extracts `all` element specification from schema definition.
    and private parseAll (schema: SchemaNode) (node: XElement): AllSpec =
        node.Elements()
        |> Seq.fold (fun (state, spec: AllSpec) node ->
            match node, state with
            | Xsd "annotation", Begin ->
                Annotation, spec
            | Xsd "element", (Begin | Annotation | Content) ->
                let element = parseElement schema node
                if element.MinOccurs > 1u then
                    failwith $"Invalid sub-element minOccurs value '%d{element.MinOccurs}'. Only '0' or '1' is allowed within <all> element."
                if element.MaxOccurs > 1u then
                    failwith $"Invalid sub-element maxOccurs value '%d{element.MaxOccurs}'. Only '0' or '1' is allowed within <all> element."
                Content, { spec with Elements = spec.Elements @ [element] }
            | _ -> node |> notExpectedIn "all"
            ) (Begin, { MinOccurs = readMinOccurs node
                        MaxOccurs = readMaxOccurs node
                        Elements = [] })
        |> snd

    and private parseAttributeArrayType (node : XElement) =
        match node |> Xml.attr (XName.Get("arrayType", XmlNamespace.Wsdl)) with
        | Some value ->
            let ns, name = match value.Split(':') with
                               | [| local |] -> node.GetDefaultNamespace().NamespaceName, local
                               | [| prefix; local |] -> Xml.resolvePrefix node prefix, local
                               | _ -> failwith "Invalid qualified name in `arrayType`."
            match System.Text.RegularExpressions.Regex.Match(name, @"^(\w+)(\[\])+$") with
            | m when m.Success -> Some(XName.Get(m.Groups[1].Value, ns), m.Groups[2].Captures.Count)
            | _ -> failwith "Expected an array type such as `xs:string[]` in `arrayType`."
        | _ -> None

    and private parseAttributeTypeDefinition name (node : XElement) : SimpleTypeDefinition =
        let parseChildElements () =
            node.Elements()
            |> Seq.fold (fun (state, spec) node ->
                match node, state with
                | Xsd "annotation", Begin -> Annotation, spec
                | Xsd "simpleType", (Begin | Annotation) -> TypeSpec, Some(parseSimpleType(node))
                | _ -> node |> notExpectedIn "attribute"
                ) (Begin, None)
            |> snd
        match node |> Xml.attr (XName.Get("type")) with
        | Some value ->
            SimpleTypeDefinition.TypeRef (Xml.parseXName node value)
        | None ->
            match parseChildElements () with
            | Some(typ) ->
                SimpleTypeDefinition.TypeSpec typ
            | _ ->
                failwith $"Attribute `{Xml.diagnosticName name}` is missing its type definition."

    and private parseGlobalAttribute (schema : SchemaNode) (node : XElement) : GlobalAttributeDefinition =
        let name = node |> Xml.reqAttr (XName.Get("name"))
        {
            Annotation = parseAnnotation node
            Name = name
            Namespace = schema.TargetNamespace.NamespaceName
            Type = parseAttributeTypeDefinition name node
            ArrayType = parseAttributeArrayType node
        }

    /// Extracts `attribute` element specification from schema definition.
    and private parseAttribute (schema : SchemaNode) (node: XElement): AttributeDefinition =
        // Handle SOAP-encoded array definition to get array dimensions.
        let annotation = parseAnnotation node
        let arrayType = parseAttributeArrayType node
        let attrUse = AttributeUse.FromNode(node)
        // Parse attribute type information.
        let nameAttr = node |> Xml.attr (XName.Get("name"))
        let refAttr = node |> Xml.attr (XName.Get("ref"))
        match nameAttr, refAttr with
        | Some _, Some _ ->
            failwith "Attribute element name and ref attribute cannot be present at the same time."
        | Some nameValue, None ->
            let ns = parseQualifiedNamespace schema.TargetNamespace.NamespaceName schema.QualifiedAttributes node
            {
                Annotation = annotation
                ArrayType = arrayType
                DefinitionSource = LocalAttribute (nameValue, ns, parseAttributeTypeDefinition nameValue node)
                Use = attrUse
            }
        | None, Some refValue ->
            {
                Annotation = annotation
                ArrayType = arrayType
                DefinitionSource = GlobalAttribute (Xml.parseXName node refValue)
                Use = attrUse
            }
        | None, None ->
            failwith "Attribute definition must contain either name or ref attribute."

    /// Extracts complexType-s `simpleContent` element specification from schema definition.
    and private parseSimpleContentRestriction (node: XElement): SimpleContentRestrictionSpec =
        node |> notImplementedIn "simpleContent restriction"

    /// Extracts `extension` element specification from schema definition.
    and private parseExtension (schema: SchemaNode) (node: XElement): ExtensionSpec =
        let parseChildElements () =
            node.Elements()
            |> Seq.fold (fun (state, spec: ComplexTypeContentSpec) node ->
                match node, state with
                | Xsd "annotation", Begin ->
                    Annotation, spec
                | (Xsd "group" | Xsd "all" | Xsd "choice"), (Begin | Annotation) ->
                    node |> notImplementedIn "extension"
                | Xsd "sequence", (Begin | Annotation) ->
                    Particle, { spec with Content = Some(ComplexTypeParticle.Sequence(parseSequence schema node)) }
                | (Xsd "attribute" | Xsd "attributeGroup"), (Begin | Annotation | Particle | Attribute) ->
                    Attribute, { spec with Attributes = spec.Attributes @ [parseAttribute schema node] }
                | Xsd "anyAttribute", (Begin | Annotation | Particle | Attribute) ->
                    node |> notImplementedIn "extension"
                | _ -> node |> notExpectedIn "extension"
                ) (Begin, { Content = None; Attributes = []; AttributeGroups = [] })
            |> snd
        { Base = node |> Xml.reqAttr (XName.Get("base")) |> Xml.parseXName node
          Content = parseChildElements() }

    /// Extracts complexType-s complexContent-s `restriction` element specification from schema definition.
    and private parseComplexContentRestriction (schema: SchemaNode) (node: XElement): ComplexContentRestrictionSpec =
        let parseChildElements () =
            node.Elements()
            |> Seq.fold (fun (state, spec: ComplexTypeContentSpec) node ->
                match node, state with
                | Xsd "annotation", Begin ->
                    Annotation, spec
                | Xsd "group", (Begin | Annotation)
                | Xsd "all", (Begin | Annotation)
                | Xsd "choice", (Begin | Annotation) ->
                    node |> notImplementedIn "complexContent restriction"
                | Xsd "sequence", (Begin | Annotation) ->
                    Particle,  { spec with Content = Some(ComplexTypeParticle.Sequence(parseSequence schema node)) }
                | Xsd "attribute", (Begin | Annotation | Particle | Attribute) ->
                    Attribute, { spec with Attributes = spec.Attributes @ [parseAttribute schema node] }
                | Xsd "attributeGroup", (Begin | Annotation | Particle | Attribute) ->
                    Attribute, { spec with AttributeGroups = spec.AttributeGroups @ [parseAttributeGroup schema node] }
                | Xsd "anyAttribute", (Begin | Annotation | Particle | Attribute) ->
                    node |> notImplementedIn "complexContent restriction"
                | _ ->
                    node |> notExpectedIn "complexContent restriction"
                ) (Begin, { Content = None; Attributes = []; AttributeGroups = [] })
            |> snd
        { Base = node |> Xml.reqAttr (XName.Get("base")) |> Xml.parseXName node
          Content = parseChildElements() }

    and private parseElementSchemaTypeDefinition (schema : SchemaNode) (node : XElement) : SchemaTypeDefinition =
        let parseChildElements () =
            node.Elements()
            |> Seq.fold (fun (state, spec: SchemaTypeDefinition option) node ->
                match node, state with
                | Xsd "annotation", Begin ->
                    Annotation, spec
                | Xsd "simpleType", (Begin | Annotation) ->
                    TypeSpec, Some(SimpleType(parseSimpleType node))
                | Xsd "complexType", (Begin | Annotation) ->
                    TypeSpec, Some(ComplexType(parseComplexType schema node))
                | (Xsd "unique" | Xsd "key" | Xsd "keyref"), (Begin | Annotation | TypeSpec | Other) ->
                    node |> notImplementedIn "element"
                | _ -> node |> notExpectedIn "element"
                ) (Begin, None)
            |> snd
        match node |> Xml.attr (XName.Get("type")) with
        | Some value ->
            SchemaTypeRef (Xml.parseXName node value)
        | None ->
            match parseChildElements () with
            | Some(elements) ->
                elements
            | None ->
                SchemaTypeRef XsdTypes.anyType

    and private parseGlobalElement (schema : SchemaNode) (node : XElement) : GlobalElementDefinition =
        let typ = parseElementSchemaTypeDefinition schema node
        let elementSpec = GlobalElementDefinition.FromNode(node, schema, typ)
        { elementSpec with Annotation = parseAnnotation(node) }

    /// Extracts `element` element specification from schema definition.
    and private parseElement (schema: SchemaNode) (node: XElement): ElementDefinition =
        // let elementSpec = ElementDefinition.FromNode(node, schema)
        let refAttr = node |> Xml.attr (XName.Get("ref"))
        let nameAttr = node |> Xml.attr (XName.Get("name"))
        match nameAttr, refAttr with
        | Some _, Some _ ->
            failwith "Attribute element name and ref attribute cannot be present at the same time."
        | Some nameValue, None ->
            let ns = parseQualifiedNamespace schema.TargetNamespace.NamespaceName schema.QualifiedElements node
            let typ = parseElementSchemaTypeDefinition schema node
            let source = LocalElement (nameValue, ns, typ)
            let elementSpec = ElementDefinition.FromNode(node, source)
            { elementSpec with Annotation = parseAnnotation(node) }
        | None, Some refValue ->
            ElementDefinition.FromNode(node, GlobalElement (Xml.parseXName node refValue))
        | None, None ->
            failwith "Element definition must contain either name or ref attribute."

    /// Extracts `simpleType` element specification from schema definition.
    and private parseSimpleType (node: XElement): SimpleTypeSpec =
        let annotation = parseAnnotation(node)
        let content =
            node.Elements()
            |> Seq.fold (fun (state, spec) node ->
                match node, state with
                | Xsd "annotation", Begin ->
                    Annotation, spec
                | Xsd "restriction", (Begin | Annotation) ->
                    Content, Some(SimpleTypeSpec.Restriction(parseSimpleTypeRestriction node, annotation))
                | Xsd "union", (Begin | Annotation) ->
                    Content, Some(Union(parseUnion node))
                | Xsd "list", (Begin | Annotation) ->
                    Content, node |> notImplementedIn "simpleType"
                | _ -> node |> notExpectedIn "simpleType"
                ) (Begin, None)
            |> snd
        match content with
        | Some content -> content
        | _ -> failwith "Element simpleType is expected to contain either restriction, list or union element."

    /// Extracts simpleType-s `restriction` element specification from schema definition.
    and private parseSimpleTypeRestriction (node: XElement): SimpleTypeRestrictionSpec =
        node.Elements()
        |> Seq.fold (fun (state, spec: SimpleTypeRestrictionSpec) node ->
            match node, state with
            | Xsd "annotation", Begin ->
                state, spec
            | Xsd "simpleType", (Begin | Annotation) ->
                TypeSpec, node |> notImplementedIn "simpleType restriction"
            | Xsd "enumeration", (Begin | Annotation | TypeSpec | Content) ->
                let value = node |> Xml.reqAttr(XName.Get("value"))
                Content, { spec with Content = spec.Content @ [Enumeration(value)] }
            | Xsd "fractionDigits", (Begin | Annotation | TypeSpec | Content) ->
                Content, { spec with Content = spec.Content @ [FractionDigits(node |> readInt "value")] }
            | Xsd "length", (Begin | Annotation | TypeSpec | Content) ->
                Content, { spec with Content = spec.Content @ [Length(node |> readInt "value")] }
            | Xsd "minLength", (Begin | Annotation | TypeSpec | Content) ->
                Content, { spec with Content = spec.Content @ [MinLength(node |> readInt "value")] }
            | Xsd "maxLength", (Begin | Annotation | TypeSpec | Content) ->
                Content, { spec with Content = spec.Content @ [MaxLength(node |> readInt "value")] }
            | Xsd "minInclusive", (Begin | Annotation | TypeSpec | Content) ->
                Content, { spec with Content = spec.Content @ [MinInclusive(node |> readDecimal "value") ] }
            | Xsd "maxInclusive", (Begin | Annotation | TypeSpec | Content) ->
                Content, { spec with Content = spec.Content @ [MaxInclusive(node |> readDecimal "value") ] }
            | Xsd "minExclusive", (Begin | Annotation | TypeSpec | Content) ->
                Content, { spec with Content = spec.Content @ [MinExclusive(node |> readDecimal "value") ] }
            | Xsd "maxExclusive", (Begin | Annotation | TypeSpec | Content) ->
                Content, { spec with Content = spec.Content @ [MaxExclusive(node |> readDecimal "value") ] }
            | Xsd "pattern", (Begin | Annotation | TypeSpec | Content) ->
                Content, { spec with Content = spec.Content @ [Pattern(node |> Xml.reqAttr(XName.Get("value")))] }
            | Xsd "totalDigits", (Begin | Annotation | TypeSpec | Content) ->
                Content, { spec with Content = spec.Content @ [TotalDigits(node |> readInt "value")] }
            | Xsd "whiteSpace", (Begin | Annotation | TypeSpec | Content) ->
                Content, { spec with Content = spec.Content @ [WhiteSpace (WhiteSpaceHandling.parse node)] }
            | (Xsd "attribute" | Xsd "attributeGroup"), (Begin | Annotation | TypeSpec | Content | Attribute) ->
                Attribute, node |> notImplementedIn "simpleType restriction"
            | Xsd "anyAttribute", (Begin | Annotation | TypeSpec | Content | Attribute) ->
                Other, node |> notImplementedIn "simpleType restriction"
            | _ -> node |> notExpectedIn "simpleType restriction"
            ) (Begin, { Base = node |> Xml.reqAttr (XName.Get("base")) |> Xml.parseXName node
                        SimpleType = None
                        Content = [] })
        |> snd

    /// Extracts simpleType-s `union` element specification from schema definition.
    and private parseUnion (node: XElement): UnionSpec =
        { MemberTypeNames =
            match node |> Xml.attr(XName.Get("memberTypes")) with
            | Some(str) ->
                str.Split(' ')
                |> Array.map (Xml.parseXNameWithDefault XNamespace.None node)
                |> List.ofArray
            | None -> []
          MemberTypes =
            node.Elements()
            |> Seq.fold (fun (state, spec) node ->
                match node, state with
                | Xsd "annotation", Begin ->
                    Annotation, spec
                | Xsd "simpleType", (Begin | Annotation) ->
                    Content, spec @ [parseSimpleType(node)]
                | _ -> node |> notExpectedIn "union"
                ) (Begin, [])
            |> snd }

    /// Extracts `attributeGroup` element specification from schema definition.
    and private parseAttributeGroup (schema : SchemaNode) (node: XElement): AttributeGroupSpec =
        node.Elements()
        |> Seq.fold (fun (state, spec: AttributeGroupSpec) node ->
            match node, state with
            | Xsd "annotation", Begin ->
                Annotation, spec
            | Xsd "attribute", (Begin | Annotation | Attribute) ->
                Attribute, { spec with Attributes = (parseAttribute schema node)::spec.Attributes }
            | Xsd "attributeGroup", (Begin | Annotation | Attribute) ->
                Attribute, { spec with AttributeGroups = (parseAttributeGroup schema node)::spec.AttributeGroups }
            | Xsd "anyAttribute", (Begin | Annotation | Attribute | Other) ->
                Other, node |> notImplementedIn "attributeGroup"
            | _ -> node |> notExpectedIn "attributeGroup"
            ) (Begin, { Annotation = ""; Attributes = []; AttributeGroups = []; AllowAny = false })
        |> snd

    and private parseElementGroup (schema: SchemaNode) (node: XElement) : ElementGroupSpec =
        node.Elements()
        |> Seq.fold (fun (state, spec: ElementGroupSpec) node ->
            match node, state with
            | Xsd "annotation", Begin ->
                Annotation, { spec with Annotation = parseAnnotation node }
            | Xsd "all", (Begin | Annotation) ->
                Content, { spec with Content = Some (ElementGroupContent.All (parseAll schema node)) }
            | Xsd "choice", (Begin | Annotation) ->
                Content, { spec with Content = Some (ElementGroupContent.Choice (parseChoice schema node)) }
            | Xsd "sequence", (Begin | Annotation) ->
                Content, { spec with Content = Some (ElementGroupContent.Sequence (parseSequence schema node)) }
            | _ -> node |> notExpectedIn "group"
            ) (Begin, { Annotation = None; MinOccurs = 1u; MaxOccurs = 1u; Content = None })
        |> snd

    /// Parses `schema` node contents and completes schemaNode definition details.
    let internal parseSchemaNode schemaNode (node: XElement) =
        node.Elements()
        |> Seq.fold (fun (state, snode, includes, imports) node ->
            match node, state with
            | Xsd "annotation", _ ->
                state, snode, includes, imports
            | Xsd "include", (Begin | Header) ->
                Header, snode, (node :: includes), imports
            | Xsd "import", (Begin | Header) ->
                let ns = node |> schemaUriAttribute "namespace" |> Option.defaultValue ""
                Header, snode, includes, ((ns, node) :: imports)
            | Xsd "redefine", (Begin | Header) ->
                node |> notImplementedIn "schema"
            | Xsd "complexType", _ ->
                let name = node |> Xml.reqAttr (XName.Get("name"))
                let typ = parseComplexType schemaNode node
                addDefinition snode.Types (snode.TargetNamespace + name) (Choice1Of2 typ)
                TypeSpec, snode, includes, imports
            | Xsd "element", _ ->
                let element = parseGlobalElement schemaNode node
                addDefinition snode.Elements (XName.Get(element.Name, element.Namespace)) element
                TypeSpec, snode, includes, imports
            | Xsd "simpleType", _ ->
                let name = node |> Xml.reqAttr (XName.Get("name"))
                let typ = parseSimpleType node
                addDefinition snode.Types (snode.TargetNamespace + name) (Choice2Of2 typ)
                TypeSpec, snode, includes, imports
            | Xsd "attribute", _ ->
                let attribute = parseGlobalAttribute schemaNode node
                addDefinition snode.Attributes (XName.Get(attribute.Name, attribute.Namespace)) attribute
                TypeSpec, snode, includes, imports
            | Xsd "attributeGroup", _ ->
                let ag = node |> parseAttributeGroup schemaNode
                match node |> Xml.attr (XName.Get("name")), node |> Xml.attr (XName.Get("ref")) with
                | Some _, Some _ ->
                    failwith $"Name and ref attributes cannot both be present (%A{node.Name.LocalName})"
                | Some(name), None ->
                    addDefinition snode.AttributeGroups (snode.TargetNamespace + name) ag
                | None, Some(ref) ->
                    let name = Xml.parseXNameWithDefault snode.TargetNamespace node ref
                    addDefinition snode.AttributeGroups name ag
                | _ ->
                    node |> notImplementedIn "schema"
                TypeSpec, snode, includes, imports
            | Xsd "group", _ ->
                let eg = node |> parseElementGroup schemaNode
                match node |> Xml.attr (XName.Get "name"), node |> Xml.attr (XName.Get "ref") with
                | Some _, Some _ ->
                    failwith $"Name and ref attributes must not be used together (%A{node.Name.LocalName})"
                | Some name, None ->
                    addDefinition snode.ElementGroups (snode.TargetNamespace + name) eg
                | None, Some ref ->
                    let name = Xml.parseXNameWithDefault snode.TargetNamespace node ref
                    addDefinition snode.ElementGroups name eg
                | _ ->
                    node |> notImplementedIn "schema"
                TypeSpec, snode, includes, imports
            | Xsd "notation", _ ->
                node |> notImplementedIn "schema"
            | _ -> node |> notExpectedIn "schema"
            ) (Begin, schemaNode, [], [])
        |> (fun (_,a,b,c) -> (a,b,c))

    // A reference base can differ from the address that supplied the XML, e.g. for a getWsdl attachment.
    type DocumentLocation =
        | FromUri of Uri
        | InlineWsdl of resolutionFolder: string
        | Attachment of securityServer: Uri * referenceBase: Uri option

        member this.Description =
            match this with
            | FromUri uri when uri.IsFile -> Http.diagnosticFileName uri
            | FromUri uri -> Http.origin uri
            | InlineWsdl _ -> "inline WSDL"
            | Attachment (server, _) -> $"getWsdl attachment from {Http.origin server}"

        member this.DescribeReference(reference: XElement) =
            let line = reference :> System.Xml.IXmlLineInfo
            let source = $"{this.Description}: xs:{reference.Name.LocalName}"
            if line.HasLineInfo() then $"{source} at line {line.LineNumber}, column {line.LinePosition}" else source

        member this.Resolve(location: string, context: string) =
            let schemaUri = function
                | true, uri -> uri
                | _ -> invalidOp $"{context}: invalid XML schemaLocation. Specify a valid file path or URL."
            let relativeTo (baseUri: Uri) =
                // An implicit file URI treats a relative fragment such as #0 as a file name.
                let baseUri = if baseUri.IsFile then Uri(baseUri.AbsoluteUri) else baseUri
                Uri.TryCreate(baseUri, location) |> schemaUri
            let source, target =
                match this with
                | FromUri uri -> Some uri, relativeTo uri
                | InlineWsdl folder ->
                    match Http.tryAbsoluteUri $"{context}: XML schema" location with
                    | Some absolute -> None, absolute
                    | None when String.IsNullOrEmpty(folder) ->
                        invalidOp $"{context}: resolving `{Http.diagnosticReference location}` requires a compiler resolution folder."
                    | None ->
                        let directory = folder.TrimEnd(IO.Path.DirectorySeparatorChar, IO.Path.AltDirectorySeparatorChar)
                        None, relativeTo (Uri(directory + string IO.Path.DirectorySeparatorChar))
                | Attachment (securityServer, Some referenceBase) -> Some securityServer, relativeTo referenceBase
                | Attachment (server, None) when location.StartsWith("//", StringComparison.Ordinal) ->
                    // A network-path reference needs a scheme, even if Uri accepts it as a UNC path.
                    let host =
                        match Uri.TryCreate(server, location) with
                        | true, uri -> uri.Authority
                        | _ -> "(redacted)"
                    invalidOp $"{context}: set SchemaBaseUri to resolve the XML schemaLocation on `{host}`."
                | Attachment (securityServer, None) ->
                    match Http.tryAbsoluteUri $"{context}: XML schema" location with
                    | Some absolute -> Some securityServer, absolute
                    | None ->
                        invalidOp $"{context}: set SchemaBaseUri to resolve relative XML schemaLocation `{Http.diagnosticReference location}`."
            source |> Option.iter (fun uri -> Http.checkDowngrade context uri target)
            if target.UserInfo <> "" then
                invalidOp $"{context}: credentials in the XML schema address at {Http.origin target} are not supported."
            if target.IsFile then
                // A relative path has neither a leading separator nor a scheme or drive
                // in its first segment. Uri can otherwise resolve file:/path on the base drive.
                let relativeFilePath () =
                    let path = location.Split([| '?'; '#' |], 2)[0]
                    // A fragment or query alone keeps the explicitly supplied base file.
                    if path = "" then true
                    else
                        let first = path.Split([| '/'; '\\' |], 2)[0]
                        first <> "" && not (first.Contains(":")) && not (Uri.TryCreate(location, UriKind.Absolute) |> fst)
                match this with
                | InlineWsdl _ -> ()
                | FromUri uri when uri.IsFile -> ()
                | Attachment (_, Some baseUri) when baseUri.IsFile && relativeFilePath () -> ()
                | _ -> invalidOp $"{context}: a remote document cannot select a local file for an XML schema."
            // An absolute path in schemaLocation is also a URI reference. Give it an
            // explicit file scheme so Uri separates the query and fragment from the path.
            if Http.isImplicitFileUri target && not target.IsUnc then
                Uri.TryCreate("file:///" + target.OriginalString.TrimStart('/'), UriKind.Absolute) |> schemaUri
            else target

    let private describeNamespace (ns: string) =
        match Uri.TryCreate(ns, UriKind.Absolute) with
        | _ when ns = "" -> "(no namespace)"
        | true, uri when Http.isHttp uri -> Http.origin uri
        | _ when ns |> Seq.forall (fun c -> Char.IsLetterOrDigit(c) || "._:-".Contains(string c)) -> ns
        | _ -> "(redacted)"

    // An included schema without a targetNamespace adopts the including namespace.
    // Copy it so its unprefixed type references can resolve differently in another include.
    let private adoptNamespace (ns: string) (node: XElement) =
        // XElement's copy constructor drops the source locations used in diagnostics.
        use reader = node.CreateReader()
        let schema = XElement.Load(reader, LoadOptions.SetLineInfo)
        schema.SetAttributeValue(XName.Get("targetNamespace"), ns)
        for element in schema.DescendantsAndSelf() do
            if element.GetDefaultNamespace() = XNamespace.None then
                element.SetAttributeValue(XName.Get("xmlns"), ns)
        schema

    type private SchemaReference =
        | Import of namespaceName: string
        | Include of includingNamespace: string

    /// Parses all type schemas defined and referenced in current WSDL document.
    let parseSchema (loadDocument: string -> Uri -> Uri * XDocument) (documentLocation: DocumentLocation) (definitions: XElement) =
        match definitions.Element(XName.Get("types", XmlNamespace.Wsdl)) with
        | null -> Map.empty
        | typesNode ->
            let visited = HashSet<Uri * string>()
            let mergedSchemas = Dictionary<string, SchemaNode>()
            let requiredNamespaces = ResizeArray<string * string>()

            let rec collect parent node =
                let schema, includes, imports = parseSchemaNode (SchemaNode.FromNode(node)) node
                let ns = schema.TargetNamespace.NamespaceName
                match mergedSchemas.TryGetValue(ns) with
                | true, existing -> existing.Merge(schema)
                | _ -> mergedSchemas.Add(ns, schema)
                for importedNamespace, reference in imports do
                    if not (List.contains importedNamespace XmlNamespace.predefined) then
                        follow parent reference (Import importedNamespace)
                for reference in includes do
                    follow parent reference (Include ns)

            and follow (parent: DocumentLocation) (reference: XElement) kind =
                let context = parent.DescribeReference(reference)
                match kind, reference |> schemaUriAttribute "schemaLocation" with
                | Import ns, None -> requiredNamespaces.Add(context, ns)
                | Include _, None -> invalidOp $"{context}: specify schemaLocation for the included XML schema."
                | _, Some location ->
                    let uri = parent.Resolve(location, context)
                    let effectiveUri, document = loadDocument $"XML schema referenced by {context}" uri
                    let source = FromUri effectiveUri
                    match document.Element(XName.Get("schema", XmlNamespace.Xsd)) with
                    | null -> invalidOp $"{context}: invalid XML schema at {source.Description}. Missing `schema` element."
                    | node ->
                        let declared = node |> schemaUriAttribute "targetNamespace"
                        let expectedNamespace, inherits =
                            match kind with
                            | Import ns -> ns, false
                            | Include ns -> ns, declared.IsNone && ns <> ""
                        if not inherits && defaultArg declared "" <> expectedNamespace then
                            invalidOp $"{context}: the XML schema at {source.Description} has a different targetNamespace."
                        // Validate every reference, but visit each document once per effective namespace.
                        if visited.Add((effectiveUri, expectedNamespace)) then
                            collect source (if inherits then adoptNamespace expectedNamespace node else node)

            typesNode.Elements(XName.Get("schema", XmlNamespace.Xsd)) |> Seq.iter (collect documentLocation)

            // A schema supplied by a later import can satisfy an earlier namespace-only import.
            for context, ns in requiredNamespaces do
                if not (mergedSchemas.ContainsKey(ns)) then
                    invalidOp $"{context}: unresolved XML schema import for `{describeNamespace ns}`. Supply a schema for this namespace or specify schemaLocation."
            mergedSchemas |> Seq.map (fun kvp -> kvp.Key, kvp.Value) |> Map.ofSeq

type internal GenerationOptions =
    { LanguageCode: string
      OperationFilter: string list
      AllowedSchemaOrigins: Set<Http.Origin>
      TrustedCertificate: Http.TrustedCertificate option }

    member this.DocumentLoader(http: Http.Client, source, localInputs) =
        http.CreateDocumentLoader(?source = source, allowedSchemaOrigins = this.AllowedSchemaOrigins,
                                  ?certificate = this.TrustedCertificate, ?localInputs = localInputs)

/// Combines operations and types documented in producer definitions.
type internal ProducerDescription =
    { LanguageCode: string
      TypeSchemas: Map<string, SchemaNode>
      Services: Service list }

    static member private Parse(loadDocument, document: XDocument, location, options: GenerationOptions) =
        match document.Element(XName.Get("definitions", XmlNamespace.Wsdl)) with
        | null -> failwith "Invalid WSDL document (`definitions` element not found)."
        | definitions ->
            { LanguageCode = options.LanguageCode
              Services = definitions |> parseServices options.LanguageCode options.OperationFilter
              TypeSchemas = definitions |> Parser.parseSchema loadDocument location }

    static member Load(http: Http.Client, uri: Uri, options: GenerationOptions, ?localInputs: Http.LocalInputs) =
        let loadDocument = options.DocumentLoader(http, Some uri, localInputs)
        let effectiveUri, document = loadDocument "WSDL" uri
        let location = Parser.DocumentLocation.FromUri(effectiveUri)
        ProducerDescription.Parse(loadDocument, document, location, options)

    static member Load(http: Http.Client, document: XDocument, options: GenerationOptions, resolutionFolder: string, ?localInputs: Http.LocalInputs) =
        let location = Parser.DocumentLocation.InlineWsdl resolutionFolder
        let loadDocument = options.DocumentLoader(http, None, localInputs)
        ProducerDescription.Parse(loadDocument, document, location, options)

    static member Load(http: Http.Client, document: XDocument, options: GenerationOptions, securityServerUri: Uri, ?schemaBaseUri: Uri, ?localInputs: Http.LocalInputs) =
        let location = Parser.DocumentLocation.Attachment(securityServerUri, schemaBaseUri)
        let loadDocument = options.DocumentLoader(http, Some securityServerUri, localInputs)
        ProducerDescription.Parse(loadDocument, document, location, options)
