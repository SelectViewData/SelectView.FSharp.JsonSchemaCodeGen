namespace SelectView.FSharp.JsonSchemaCodeGen

open System
open System.Collections.Generic
open System.Globalization
open System.Security.Cryptography
open System.Text
open System.Text.Json
open System.Text.Json.Nodes
open System.Text.RegularExpressions

/// Names used in the generated F# source.
type GeneratorOptions = {
  Namespace: string
  TypeName: string
  ModuleName: string
}

/// Why a schema could not be turned into F# source.
type GeneratorError =
  | InvalidSchema of string
  | UnsupportedKeyword of keyword: string
  | UnsupportedSchemaShape of path: string * reason: string

module GeneratorError =
  let message =
    function
    | InvalidSchema message -> message
    | UnsupportedKeyword keyword -> $"Unsupported JSON Schema keyword '{keyword}'."
    | UnsupportedSchemaShape(path, reason) -> $"Unsupported schema at {path}: {reason.TrimEnd('.')}."

type private SchemaType =
  | Object of ObjectSchema
  | String of StringConstraints
  | Integer of Bounds<int>
  | Number of Bounds<decimal>
  | Boolean
  | Array of ArraySchema
  | Nullable of SchemaType

and private ObjectSchema = {
  Required: Set<string>
  AdditionalProperties: bool
  Properties: Map<string, Property>
  Description: string option
}

and private Property = {
  Schema: SchemaType
  Description: string option
  /// The "default" value, already checked against Schema.
  Default: JsonElement option
}

and private ArraySchema = {
  Items: SchemaType
  MinItems: int option
  MaxItems: int option
}

and private Bounds<'T> = {
  Minimum: 'T option
  Maximum: 'T option
}

and private StringConstraints = {
  MinLength: int option
  MaxLength: int option
  Pattern: string option
  Enum: string list option
  Format: StringFormat option
}

and private StringFormat =
  | FormatUuid
  | FormatDateTime
  | FormatDate
  | FormatTime
  | FormatUri

module private StringFormat =
  let all = [
    "uuid", FormatUuid
    "date-time", FormatDateTime
    "date", FormatDate
    "time", FormatTime
    "uri", FormatUri
  ]

  let keyword format =
    all |> List.find (snd >> (=) format) |> fst

  let typeName =
    function
    | FormatUuid -> "System.Guid"
    | FormatDateTime -> "System.DateTimeOffset"
    | FormatDate -> "System.DateOnly"
    | FormatTime -> "System.TimeOnly"
    | FormatUri -> "System.Uri"

  let parserName =
    function
    | FormatUuid -> "Format.uuid"
    | FormatDateTime -> "Format.dateTime"
    | FormatDate -> "Format.date"
    | FormatTime -> "Format.time"
    | FormatUri -> "Format.uri"

module private Result =
  type ResultBuilder() =
    member _.Bind(value, binder) = Result.bind binder value
    member _.Return(value) = Ok value
    member _.ReturnFrom(value) = value
    member _.Zero() = Ok()

  let result = ResultBuilder()

  let traverse (folder: 'State -> 'T -> Result<'State, 'Error>) (state: 'State) values =
    let rec loop state remaining =
      match remaining with
      | [] -> Ok state
      | head :: tail ->
        match folder state head with
        | Ok state -> loop state tail
        | Error error -> Error error

    loop state values

module private Json =
  let tryGetProperty (name: string) (element: JsonElement) =
    let mutable value = Unchecked.defaultof<JsonElement>

    if element.ValueKind = JsonValueKind.Object && element.TryGetProperty(name, &value) then
      Some value
    else
      None

  let stringValue path name element =
    match tryGetProperty name element with
    | None -> Ok None
    | Some value when value.ValueKind = JsonValueKind.String -> Ok(value.GetString() |> Option.ofObj)
    | Some _ -> Error(UnsupportedSchemaShape($"{path}.{name}", "Expected a string."))

  let decimalValue path name element =
    match tryGetProperty name element with
    | None -> Ok None
    | Some value when value.ValueKind = JsonValueKind.Number ->
      let mutable number = 0M

      if value.TryGetDecimal(&number) then
        Ok(Some number)
      else
        Error(UnsupportedSchemaShape($"{path}.{name}", "Number is outside the decimal range."))
    | Some _ -> Error(UnsupportedSchemaShape($"{path}.{name}", "Expected a number."))

  /// A whole number (1 or 1.0) within the int range.
  let intValue path name element =
    decimalValue path name element
    |> Result.bind (function
      | Some number when
        Decimal.Truncate number = number
        && number >= decimal Int32.MinValue
        && number <= decimal Int32.MaxValue
        ->
        Ok(Some(int number))
      | Some _ ->
        Error(
          UnsupportedSchemaShape($"{path}.{name}", $"Expected an integer between {Int32.MinValue} and {Int32.MaxValue}.")
        )
      | None -> Ok None)

  let boolValue path name defaultValue element =
    match tryGetProperty name element with
    | None -> Ok defaultValue
    | Some value when value.ValueKind = JsonValueKind.True -> Ok true
    | Some value when value.ValueKind = JsonValueKind.False -> Ok false
    | Some _ -> Error(UnsupportedSchemaShape($"{path}.{name}", "Expected a boolean."))

/// Runs a schema through the JsonContracts runtime, so generation-time checks use the generated parsers' rules.
module private SchemaValidator =
  open SelectView.FSharp.JsonSchemaCodeGen.JsonContracts

  module RJson = SelectView.FSharp.JsonSchemaCodeGen.JsonContracts.Json

  let private unitOf parser = RJson.map ignore parser

  let private constrain constraints parser =
    constraints |> List.choose id |> List.fold (fun parser constrain -> constrain parser) parser

  let rec parser schema : JsonParser<unit> =
    match schema with
    | String constraints ->
      let raw =
        RJson.string
        |> constrain [
          constraints.MinLength |> Option.map Constraint.minLength
          constraints.MaxLength |> Option.map Constraint.maxLength
          constraints.Pattern |> Option.map Constraint.pattern
          constraints.Enum |> Option.map Constraint.oneOf
        ]

      match constraints.Format with
      | None -> unitOf raw
      | Some FormatUuid -> unitOf (Format.uuid raw)
      | Some FormatDateTime -> unitOf (Format.dateTime raw)
      | Some FormatDate -> unitOf (Format.date raw)
      | Some FormatTime -> unitOf (Format.time raw)
      | Some FormatUri -> unitOf (Format.uri raw)
    | Integer bounds ->
      RJson.int32
      |> constrain [ bounds.Minimum |> Option.map Constraint.minimum; bounds.Maximum |> Option.map Constraint.maximum ]
      |> unitOf
    | Number bounds ->
      RJson.decimal
      |> constrain [
        bounds.Minimum |> Option.map Constraint.decimalMinimum
        bounds.Maximum |> Option.map Constraint.decimalMaximum
      ]
      |> unitOf
    | Boolean -> unitOf RJson.bool
    | Array arraySchema ->
      RJson.array (parser arraySchema.Items)
      |> constrain [
        arraySchema.MinItems |> Option.map Constraint.minItems
        arraySchema.MaxItems |> Option.map Constraint.maxItems
      ]
      |> unitOf
    | Nullable inner -> unitOf (RJson.nullable (parser inner))
    | Object objectSchema ->
      let builder = JsonObject.parse

      objectSchema.Properties
      |> Seq.map (fun pair ->
        if objectSchema.Required.Contains pair.Key then
          Field.required pair.Key (parser pair.Value.Schema)
        else
          builder.BindReturn(Field.optional pair.Key (parser pair.Value.Schema), ignore))
      |> Seq.fold
        (fun fields field -> builder.BindReturn(builder.MergeSources(fields, field), ignore))
        { Names = []; Parse = fun _ _ -> Ok() }
      |> builder.Run

  /// Checks a "default" value against the schema of its property.
  let checkDefault path schema (value: JsonElement) =
    match (parser schema).Parse "default" value with
    | Ok() -> Ok()
    | Error errors ->
      let messages = errors |> List.map _.Message |> String.concat " "
      Error(UnsupportedSchemaShape(path, $"default does not match the property schema: {messages}"))

module private SchemaParser =
  let private commonKeywords =
    Set.ofList [ "$schema"; "title"; "description"; "type"; "default" ]

  // A keyword is accepted only on the type it constrains, so it can never be silently ignored.
  let private keywordsByType =
    Map.ofList [
      "object", Set.ofList [ "properties"; "required"; "additionalProperties" ]
      "string", Set.ofList [ "enum"; "minLength"; "maxLength"; "pattern"; "format" ]
      "integer", Set.ofList [ "minimum"; "maximum" ]
      "number", Set.ofList [ "minimum"; "maximum" ]
      "boolean", Set.empty
      "array", Set.ofList [ "items"; "minItems"; "maxItems" ]
    ]

  let private knownKeywords =
    keywordsByType |> Map.values |> Set.unionMany |> Set.union commonKeywords

  let private ensureKnownKeywords (element: JsonElement) =
    element.EnumerateObject()
    |> Seq.tryFind (fun property -> not (knownKeywords.Contains property.Name))
    |> function
      | Some property -> Error(UnsupportedKeyword property.Name)
      | None -> Ok()

  let private ensureKeywordsApply path schemaType (element: JsonElement) =
    match Map.tryFind schemaType keywordsByType with
    | None -> Error(UnsupportedSchemaShape($"{path}.type", $"Unsupported type '{schemaType}'."))
    | Some keywords ->
      element.EnumerateObject()
      |> Seq.tryFind (fun property ->
        not (commonKeywords.Contains property.Name || keywords.Contains property.Name))
      |> function
        | Some property ->
          Error(
            UnsupportedSchemaShape(
              $"{path}.{property.Name}",
              $"Keyword '{property.Name}' does not apply to type '{schemaType}'."
            )
          )
        | None -> Ok()

  let private schemaTypes path (element: JsonElement) =
    match Json.tryGetProperty "type" element with
    | None -> Error(UnsupportedSchemaShape(path, "Missing type."))
    | Some value when value.ValueKind = JsonValueKind.String ->
      match value.GetString() with
      | Null -> Error(UnsupportedSchemaShape($"{path}.type", "Expected a type."))
      | NonNull value -> Ok(value, false)
    | Some value when value.ValueKind = JsonValueKind.Array ->
      let types =
        value.EnumerateArray()
        |> Seq.map (fun item ->
          if item.ValueKind = JsonValueKind.String then
            item.GetString() |> Option.ofObj
          else
            None)
        |> Seq.toList

      if types |> List.exists Option.isNone then
        Error(UnsupportedSchemaShape($"{path}.type", "Expected string type names."))
      else
        let types = types |> List.choose id
        let nonNullTypes = types |> List.filter ((<>) "null")
        let allowsNull = types.Length <> nonNullTypes.Length

        match nonNullTypes with
        | [ schemaType ] -> Ok(schemaType, allowsNull)
        | _ -> Error(UnsupportedSchemaShape($"{path}.type", "Only one non-null JSON type is supported."))
    | Some _ -> Error(UnsupportedSchemaShape($"{path}.type", "Expected a string or string array."))

  let private requiredProperties path (element: JsonElement) =
    match Json.tryGetProperty "required" element with
    | None -> Ok Set.empty
    | Some value when value.ValueKind = JsonValueKind.Array ->
      value.EnumerateArray()
      |> Seq.map (fun item ->
        if item.ValueKind = JsonValueKind.String then
          item.GetString() |> Option.ofObj
        else
          None)
      |> Seq.toList
      |> fun values ->
          if values |> List.exists Option.isNone then
            Error(UnsupportedSchemaShape($"{path}.required", "Expected string property names."))
          else
            Ok(values |> List.choose id |> Set.ofList)
    | Some _ -> Error(UnsupportedSchemaShape($"{path}.required", "Expected an array."))

  /// String enum values. null is allowed in enum exactly when the type allows null, so the two never disagree.
  let private enumValues path nullable (element: JsonElement) =
    let path = $"{path}.enum"

    match Json.tryGetProperty "enum" element with
    | None -> Ok None
    | Some value when value.ValueKind = JsonValueKind.Array ->
      let items = value.EnumerateArray() |> Seq.toList
      let hasNull = items |> List.exists (fun item -> item.ValueKind = JsonValueKind.Null)

      let strings =
        items
        |> List.choose (fun item ->
          if item.ValueKind = JsonValueKind.String then
            item.GetString() |> Option.ofObj
          else
            None)

      if items.IsEmpty then
        Error(UnsupportedSchemaShape(path, "enum must contain at least one value."))
      elif strings.Length + (if hasNull then 1 else 0) <> items.Length then
        Error(UnsupportedSchemaShape(path, "Only string enum values (plus one null for a nullable type) are supported."))
      elif hasNull && not nullable then
        Error(UnsupportedSchemaShape(path, "enum contains null, but type does not allow null."))
      elif nullable && not hasNull then
        Error(UnsupportedSchemaShape(path, "type allows null, but enum does not contain null. Add null to enum or remove it from type."))
      elif strings.IsEmpty then
        Error(UnsupportedSchemaShape(path, "enum must contain at least one string value."))
      else
        Ok(Some strings)
    | Some _ -> Error(UnsupportedSchemaShape(path, "Expected an array."))

  let private nonNegative path name element =
    Json.intValue path name element
    |> Result.bind (function
      | Some value when value < 0 ->
        Error(UnsupportedSchemaShape($"{path}.{name}", "Expected a non-negative integer."))
      | value -> Ok value)

  let private ordered path lowerName upperName lower upper =
    match lower, upper with
    | Some lower, Some upper when lower > upper ->
      Error(UnsupportedSchemaShape(path, $"{lowerName} ({lower}) is greater than {upperName} ({upper})."))
    | _ -> Ok()

  let private validPattern path pattern =
    match pattern with
    | None -> Ok()
    | Some pattern ->
      try
        Regex(pattern) |> ignore
        Ok()
      with :? ArgumentException as ex ->
        Error(UnsupportedSchemaShape($"{path}.pattern", $"Invalid regular expression: {ex.Message}"))

  let private stringFormat path element =
    Json.stringValue path "format" element
    |> Result.bind (function
      | None -> Ok None
      | Some name ->
        match StringFormat.all |> List.tryFind (fst >> (=) name) with
        | Some(_, format) -> Ok(Some format)
        | None ->
          let supported = StringFormat.all |> List.map fst |> String.concat ", "
          Error(UnsupportedSchemaShape($"{path}.format", $"Unsupported format '{name}'. Supported formats: {supported}.")))

  /// A description worth rendering: a non-blank string.
  let private description path element =
    Json.stringValue path "description" element
    |> Result.map (Option.filter (String.IsNullOrWhiteSpace >> not))

  /// allowDefault is true only for object properties, the one place where a value can be missing.
  let rec private parseSchema path allowDefault (element: JsonElement) =
    if element.ValueKind <> JsonValueKind.Object then
      Error(UnsupportedSchemaShape(path, "Expected a schema object."))
    else
      Result.result {
        do! ensureKnownKeywords element
        let! _ = Json.stringValue path "title" element
        let! _ = description path element

        match Json.tryGetProperty "default" element with
        | Some _ when not allowDefault ->
          return!
            Error(
              UnsupportedSchemaShape(
                $"{path}.default",
                "default is only supported on optional object properties, where it replaces a missing value."
              )
            )
        | _ ->
          let! schemaType, nullable = schemaTypes path element
          do! ensureKeywordsApply path schemaType element
          let! parsed = parseNonNullable path schemaType nullable element
          return if nullable then Nullable parsed else parsed
      }

  and private parseProperty path required (element: JsonElement) = Result.result {
    let! schema = parseSchema path true element
    let! description = description path element

    let! defaultValue =
      match Json.tryGetProperty "default" element with
      | None -> Ok None
      | Some _ when required ->
        Error(
          UnsupportedSchemaShape(
            $"{path}.default",
            "default is not allowed on a required property: a required property is never missing."
          )
        )
      | Some value -> SchemaValidator.checkDefault $"{path}.default" schema value |> Result.map (fun () -> Some(value.Clone()))

    return {
      Schema = schema
      Description = description
      Default = defaultValue
    }
  }

  and private parseNonNullable path schemaType nullable element = Result.result {
    match schemaType with
    | "object" ->
      let! required = requiredProperties path element
      let! additionalProperties = Json.boolValue path "additionalProperties" true element

      let! properties =
        match Json.tryGetProperty "properties" element with
        | None -> Ok Map.empty
        | Some properties when properties.ValueKind = JsonValueKind.Object ->
          properties.EnumerateObject()
          |> Seq.toList
          |> Result.traverse
            (fun state property ->
              parseProperty $"{path}.properties.{property.Name}" (required.Contains property.Name) property.Value
              |> Result.map (fun parsed -> Map.add property.Name parsed state))
            Map.empty
        | Some _ -> Error(UnsupportedSchemaShape($"{path}.properties", "Expected an object."))

      match required |> Seq.tryFind (properties.ContainsKey >> not) with
      | Some name ->
        return!
          Error(UnsupportedSchemaShape($"{path}.required", $"Required property '{name}' is not defined in properties."))
      | None ->
        let! description = description path element

        // Object parsers report every property they do not read, so a schema must forbid additional properties.
        do!
          if additionalProperties then
            Error(UnsupportedSchemaShape(path, "Generated object parsers require additionalProperties=false."))
          else
            Ok()

        return
          Object {
            Required = required
            AdditionalProperties = additionalProperties
            Properties = properties
            Description = description
          }

    | "string" ->
      let! enum = enumValues path nullable element
      let! minLength = nonNegative path "minLength" element
      let! maxLength = nonNegative path "maxLength" element
      do! ordered path "minLength" "maxLength" minLength maxLength
      let! pattern = Json.stringValue path "pattern" element
      do! validPattern path pattern
      let! format = stringFormat path element

      return
        String {
          MinLength = minLength
          MaxLength = maxLength
          Pattern = pattern
          Enum = enum
          Format = format
        }

    | "integer" ->
      let! minimum = Json.intValue path "minimum" element
      let! maximum = Json.intValue path "maximum" element
      do! ordered path "minimum" "maximum" minimum maximum
      return Integer { Minimum = minimum; Maximum = maximum }

    | "number" ->
      let! minimum = Json.decimalValue path "minimum" element
      let! maximum = Json.decimalValue path "maximum" element
      do! ordered path "minimum" "maximum" minimum maximum
      return Number { Minimum = minimum; Maximum = maximum }

    | "boolean" -> return Boolean

    | "array" ->
      let! items =
        match Json.tryGetProperty "items" element with
        | Some items -> parseSchema $"{path}.items" false items
        | None -> Error(UnsupportedSchemaShape($"{path}.items", "Array schemas must define items."))

      let! minItems = nonNegative path "minItems" element
      let! maxItems = nonNegative path "maxItems" element
      do! ordered path "minItems" "maxItems" minItems maxItems

      return
        Array {
          Items = items
          MinItems = minItems
          MaxItems = maxItems
        }

    | unsupported ->
      return! Error(UnsupportedSchemaShape($"{path}.type", $"Unsupported type '{unsupported}'."))
  }

  let parse element = parseSchema "$" false element

module private Renderer =
  open SelectView.FSharp.JsonSchemaCodeGen.JsonContracts

  module RJson = SelectView.FSharp.JsonSchemaCodeGen.JsonContracts.Json

  let private fsharpKeywords =
    Set.ofList [
      "abstract"
      "and"
      "as"
      "assert"
      "base"
      "begin"
      "class"
      "default"
      "delegate"
      "do"
      "done"
      "downcast"
      "downto"
      "elif"
      "else"
      "end"
      "exception"
      "extern"
      "false"
      "finally"
      "fixed"
      "for"
      "fun"
      "function"
      "global"
      "if"
      "in"
      "inherit"
      "inline"
      "interface"
      "internal"
      "lazy"
      "let"
      "match"
      "member"
      "module"
      "mutable"
      "namespace"
      "new"
      "null"
      "of"
      "open"
      "or"
      "override"
      "private"
      "public"
      "rec"
      "return"
      "sig"
      "static"
      "struct"
      "then"
      "to"
      "true"
      "try"
      "type"
      "upcast"
      "use"
      "val"
      "void"
      "when"
      "while"
      "with"
      "yield"
    ]

  let private identifierRegex =
    Regex("^[A-Za-z_][A-Za-z0-9_']*$", RegexOptions.Compiled)

  let private pascalCase (value: string) =
    Regex.Replace(
      value,
      "(^|[-_\\s]+)([a-zA-Z0-9])",
      MatchEvaluator(fun m -> m.Groups[2].Value.ToUpperInvariant())
    )

  let private bindingName (propertyName: string) =
    let name = pascalCase propertyName

    if String.IsNullOrEmpty name then
      name
    else
      name.Substring(0, 1).ToLowerInvariant() + name.Substring(1)

  let private isValidIdentifier (name: string) =
    identifierRegex.IsMatch name && not (fsharpKeywords.Contains name)

  // JSON string escapes are valid F# string escapes; the relaxed encoder keeps regex patterns readable.
  let private escapeOptions =
    JsonSerializerOptions(Encoder = System.Text.Encodings.Web.JavaScriptEncoder.UnsafeRelaxedJsonEscaping)

  let private escapeString (value: string) = JsonSerializer.Serialize(value, escapeOptions)

  let private decimalCode (value: decimal) =
    value.ToString(CultureInfo.InvariantCulture) + "M"

  let private indent spaces (value: string) =
    let prefix = String.replicate spaces " "

    value.Split('\n')
    |> Array.map (fun line ->
      if String.IsNullOrWhiteSpace line then
        line
      else
        prefix + line)
    |> String.concat "\n"

  // The root schema uses the empty property name: a root array of objects gives <TypeName>Item,
  // a root nullable object gives <TypeName>Value.
  let private nestedTypeName parentTypeName propertyName =
    parentTypeName + (if propertyName = "" then "Value" else pascalCase propertyName)

  /// Objects reachable from a property schema through nullable and array wrappers: (schema path, type name, schema).
  let private nestedObjectSchemas path parentTypeName propertyName schema =
    let rec loop path currentPropertyName currentSchema =
      match currentSchema with
      | Nullable inner -> loop path currentPropertyName inner
      | Object nestedSchema -> [ path, nestedTypeName parentTypeName currentPropertyName, nestedSchema ]
      | Array arraySchema -> loop $"{path}.items" (currentPropertyName + "Item") arraySchema.Items
      | String _
      | Integer _
      | Number _
      | Boolean -> []

    loop path propertyName schema

  /// Every object schema below the root, each one after the objects it contains (F# definition order).
  let private nestedObjects options schema =
    let rec below path parentTypeName propertyName schema =
      nestedObjectSchemas path parentTypeName propertyName schema
      |> List.collect (fun (path, typeName, objectSchema) ->
        propertiesOf path typeName objectSchema @ [ path, typeName, objectSchema ])

    and propertiesOf path typeName (objectSchema: ObjectSchema) =
      objectSchema.Properties
      |> Seq.toList
      |> List.collect (fun pair -> below $"{path}.properties.{pair.Key}" typeName pair.Key pair.Value.Schema)

    match schema with
    | Object objectSchema -> propertiesOf "$" options.TypeName objectSchema
    | _ -> below "$" options.TypeName "" schema

  let private validateUnique values errorPath duplicateMessage =
    values
    |> List.groupBy snd
    |> List.tryPick (fun (_, items) ->
      match items with
      | []
      | [ _ ] -> None
      | duplicates ->
        let sourceNames = duplicates |> List.map fst |> String.concat "', '"

        Some(UnsupportedSchemaShape(errorPath, duplicateMessage sourceNames)))

  let private validateObject path (objectSchema: ObjectSchema) =
    let properties = objectSchema.Properties |> Seq.toList

    let propertyIdentifiers =
      properties |> List.map (fun pair -> pair.Key, pascalCase pair.Key)

    let bindingIdentifiers =
      properties |> List.map (fun pair -> pair.Key, bindingName pair.Key)

    let invalidIdentifier kind identifiers =
      identifiers
      |> List.tryPick (fun (propertyName, identifier) ->
        if isValidIdentifier identifier then
          None
        else
          Some(
            UnsupportedSchemaShape(
              $"{path}.properties.{propertyName}",
              $"Property name generates invalid F# {kind} identifier '{identifier}'."
            )
          ))

    let collision kind identifiers =
      validateUnique identifiers $"{path}.properties" (fun sourceNames ->
        $"Property names '{sourceNames}' generate the same F# {kind} identifier.")

    [
      invalidIdentifier "field" propertyIdentifiers
      invalidIdentifier "binding" bindingIdentifiers
      collision "field" propertyIdentifiers
      collision "binding" bindingIdentifiers
    ]
    |> List.tryPick id
    |> function
      | Some error -> Error error
      | None -> Ok()

  let private validateOptions options =
    let namespaceSegments =
      options.Namespace.Split('.', StringSplitOptions.RemoveEmptyEntries)
      |> Array.toList

    let invalidNamespace = namespaceSegments |> List.tryFind (isValidIdentifier >> not)

    match invalidNamespace with
    | Some segment ->
      Error(UnsupportedSchemaShape("$", $"Namespace segment '{segment}' is not a valid F# identifier."))
    | None when String.IsNullOrWhiteSpace options.Namespace ->
      Error(UnsupportedSchemaShape("$", "Namespace is required."))
    | None when not (isValidIdentifier options.TypeName) ->
      Error(UnsupportedSchemaShape("$", $"Type name '{options.TypeName}' is not a valid F# identifier."))
    | None when not (isValidIdentifier options.ModuleName) ->
      Error(UnsupportedSchemaShape("$", $"Module name '{options.ModuleName}' is not a valid F# identifier."))
    | None -> Ok()

  let validate options schema = Result.result {
    do! validateOptions options

    do!
      match schema with
      | Object objectSchema -> validateObject "$" objectSchema
      | _ -> Ok()

    let nested = nestedObjects options schema

    do!
      nested
      |> Result.traverse
        (fun () (path, typeName, objectSchema) ->
          if isValidIdentifier typeName then
            validateObject path objectSchema
          else
            Error(UnsupportedSchemaShape(path, $"Property name generates invalid F# type identifier '{typeName}'.")))
        ()

    let reservedNames =
      if options.ModuleName = options.TypeName then
        [ options.TypeName ]
      else
        [ options.TypeName; options.ModuleName ]

    let typeNames =
      (reservedNames @ (nested |> List.map (fun (_, typeName, _) -> typeName)))
      |> List.map (fun typeName -> typeName, typeName)

    do!
      match
        validateUnique typeNames "$" (fun sourceNames -> $"Generated nested type names collide: '{sourceNames}'.")
      with
      | Some error -> Error error
      | None -> Ok()
  }

  let rec private typeCode parentTypeName propertyName (required: bool) (schema: SchemaType) =
    let core =
      match schema with
      | Nullable inner -> $"{typeCode parentTypeName propertyName true inner} option"
      | Object _ -> nestedTypeName parentTypeName propertyName
      | String { Format = Some format } -> StringFormat.typeName format
      | String _ -> "string"
      | Integer _ -> "int"
      | Number _ -> "decimal"
      | Boolean -> "bool"
      | Array arraySchema ->
        let itemPropertyName = propertyName + "Item"
        $"{typeCode parentTypeName itemPropertyName true arraySchema.Items} list"

    match schema with
    | Nullable _ -> core
    | _ -> if required then core else $"{core} option"

  let private pipeline parser constraints =
    (parser, constraints)
    ||> List.fold (fun parser constraintCode -> $"{parser} |> {constraintCode}")

  // Negative literals are parenthesized so they stay arguments, not subtractions.
  let private literal (value: string) =
    if value.StartsWith "-" then $"({value})" else value

  let rec private parserCode parentTypeName propertyName schema =
    match schema with
    | String constraints ->
      // JSON Schema keywords are a conjunction: enum is checked together with the length and pattern keywords.
      pipeline "Json.string" [
        match constraints.MinLength with
        | Some minLength -> $"Constraint.minLength {minLength}"
        | None -> ()

        match constraints.MaxLength with
        | Some maxLength -> $"Constraint.maxLength {maxLength}"
        | None -> ()

        match constraints.Pattern with
        | Some pattern -> $"Constraint.pattern {escapeString pattern}"
        | None -> ()

        match constraints.Enum with
        | Some values -> $"""Constraint.oneOf [ {values |> List.map escapeString |> String.concat "; "} ]"""
        | None -> ()

        // The keywords above check the raw string; the format conversion runs last.
        match constraints.Format with
        | Some format -> StringFormat.parserName format
        | None -> ()
      ]

    | Integer bounds ->
      let code (value: int) =
        value.ToString(CultureInfo.InvariantCulture) |> literal

      pipeline "Json.int32" [
        match bounds.Minimum with
        | Some minimum -> $"Constraint.minimum {code minimum}"
        | None -> ()

        match bounds.Maximum with
        | Some maximum -> $"Constraint.maximum {code maximum}"
        | None -> ()
      ]

    | Number bounds ->
      let code value = decimalCode value |> literal

      pipeline "Json.decimal" [
        match bounds.Minimum with
        | Some minimum -> $"Constraint.decimalMinimum {code minimum}"
        | None -> ()

        match bounds.Maximum with
        | Some maximum -> $"Constraint.decimalMaximum {code maximum}"
        | None -> ()
      ]

    | Boolean -> "Json.bool"

    | Array arraySchema ->
      let itemPropertyName = propertyName + "Item"

      pipeline $"Json.array ({parserCode parentTypeName itemPropertyName arraySchema.Items})" [
        match arraySchema.MinItems with
        | Some minItems -> $"Constraint.minItems {minItems}"
        | None -> ()

        match arraySchema.MaxItems with
        | Some maxItems -> $"Constraint.maxItems {maxItems}"
        | None -> ()
      ]

    | Nullable schema -> $"Json.nullable ({parserCode parentTypeName propertyName schema})"

    | Object _ -> $"{nestedTypeName parentTypeName propertyName}.parser"

  /// A property with a default is never missing, so only nullability can make its type an option.
  let private isAlwaysPresent (objectSchema: ObjectSchema) name (property: Property) =
    objectSchema.Required.Contains name || property.Default.IsSome

  /// Code that can be passed as one function argument.
  let private argument (code: string) =
    if
      code.StartsWith "\"" || code.StartsWith "[" || code.StartsWith "(" || Regex.IsMatch(code, "^[A-Za-z0-9.]+$")
    then
      code
    else
      $"({code})"

  // Defaults are validated before rendering, so the runtime parsers always succeed here.
  let private parsed (parser: JsonParser<'T>) json =
    match parser.Parse "default" json with
    | Ok value -> value
    | Error errors -> invalidOp $"Unexpected invalid default: %A{errors}"

  let private parseExactCode typeName (value: string) =
    $"{typeName}.ParseExact({escapeString value}, \"o\", System.Globalization.CultureInfo.InvariantCulture)"

  /// F# code for the value that the generated parser returns for this JSON value.
  let rec private valueCode parentTypeName propertyName schema (json: JsonElement) =
    match schema with
    | Nullable inner ->
      if json.ValueKind = JsonValueKind.Null then
        "None"
      else
        $"Some {argument (valueCode parentTypeName propertyName inner json)}"
    | String constraints ->
      let value = parsed RJson.string json

      match constraints.Format with
      | None -> escapeString value
      | Some FormatUuid -> $"""System.Guid {escapeString ((Guid.Parse value).ToString "D")}"""
      | Some FormatDateTime ->
        (parsed (Format.dateTime RJson.string) json).ToString("o", CultureInfo.InvariantCulture)
        |> parseExactCode "System.DateTimeOffset"
      | Some FormatDate ->
        let date = parsed (Format.date RJson.string) json
        $"System.DateOnly({date.Year}, {date.Month}, {date.Day})"
      | Some FormatTime ->
        (parsed (Format.time RJson.string) json).ToString("o", CultureInfo.InvariantCulture)
        |> parseExactCode "System.TimeOnly"
      | Some FormatUri -> $"System.Uri {escapeString value}"
    | Integer _ -> (parsed RJson.int32 json).ToString(CultureInfo.InvariantCulture) |> literal
    | Number _ -> decimalCode (parsed RJson.decimal json) |> literal
    | Boolean -> if parsed RJson.bool json then "true" else "false"
    | Array arraySchema ->
      json.EnumerateArray()
      |> Seq.map (valueCode parentTypeName (propertyName + "Item") arraySchema.Items)
      |> String.concat "; "
      |> fun items -> if items = "" then "[]" else $"[ {items} ]"
    | Object objectSchema ->
      let typeName = nestedTypeName parentTypeName propertyName

      if objectSchema.Properties.IsEmpty then
        $"{typeName}()"
      else
        let fields =
          objectSchema.Properties
          |> Seq.map (fun pair ->
            let fieldValue =
              match Json.tryGetProperty pair.Key json, pair.Value.Default with
              | None, Some defaultValue -> valueCode typeName pair.Key pair.Value.Schema defaultValue
              | None, None -> "None"
              | Some value, _ ->
                let code = valueCode typeName pair.Key pair.Value.Schema value

                match pair.Value.Schema with
                | Nullable _ -> code
                | _ when isAlwaysPresent objectSchema pair.Key pair.Value -> code
                | _ -> $"Some {argument code}"

            $"{pascalCase pair.Key} = {fieldValue}")
          |> String.concat "; "

        // The annotation picks the right record when two records share field names.
        $"({{ {fields} }} : {typeName})"

  // Missing and null are different in JSON Schema: only a nullable type accepts an explicit null.
  let private fieldParserCode parentTypeName (required: bool) name (property: Property) =
    let parser schema = parserCode parentTypeName name schema

    match required, property.Default, property.Schema with
    | true, _, schema -> $"Field.required {escapeString name} ({parser schema})"
    | false, Some value, schema ->
      let defaultCode = valueCode parentTypeName name schema value |> argument
      $"Field.optionalWithDefault {escapeString name} {defaultCode} ({parser schema})"
    | false, None, Nullable inner -> $"Field.optionalNullable {escapeString name} ({parser inner})"
    | false, None, schema -> $"Field.optional {escapeString name} ({parser schema})"

  let private descriptionAttribute (description: string option) =
    description
    |> Option.map (fun description -> $"[<System.ComponentModel.Description({escapeString description})>]")
    |> Option.toList

  let private renderFieldsParser typeName (objectSchema: ObjectSchema) =
    let properties = objectSchema.Properties |> Seq.toList
    let arguments = properties |> List.map (fun pair -> bindingName pair.Key)

    let fieldBindings =
      properties
      |> List.mapi (fun index pair ->
        let required = objectSchema.Required.Contains(pair.Key)
        let binder = if index = 0 then "let!" else "and!"
        let argument = arguments[index]

        $"""  {binder} {argument} =
    {fieldParserCode typeName required pair.Key pair.Value}""")
      |> String.concat "\n\n"

    let assignments =
      (properties, arguments)
      ||> List.map2 (fun pair argument -> $"    {pascalCase pair.Key} = {argument}")
      |> String.concat "\n"

    $"""JsonObject.parse {{
{fieldBindings}

  return {{
{assignments}
  }}
}}"""

  let private renderObjectParser typeName (objectSchema: ObjectSchema) =
    if objectSchema.Properties.IsEmpty then
      $"JsonObject.empty |> Json.map (fun () -> {typeName}())"
    else
      renderFieldsParser typeName objectSchema

  let private renderRecord typeName schema =
    match schema with
    | Object objectSchema when objectSchema.Properties.IsEmpty ->
      // A record needs at least one field, so an empty object is a field-less struct; it serializes as {}.
      // Its equality is explicit: F# 10 compiles `=` on tuples and records holding a `struct end` value to false.
      [ "[<Struct; CustomEquality; NoComparison>]" ]
      @ descriptionAttribute objectSchema.Description
      @ [
        $"type {typeName} ="
        $"  override _.Equals(other: obj) = other :? {typeName}"
        "  override _.GetHashCode() = 0"
      ]
      |> String.concat "\n"
    | Object objectSchema ->
      let fields =
        objectSchema.Properties
        |> Seq.collect (fun pair ->
          let fieldType =
            typeCode typeName pair.Key (isAlwaysPresent objectSchema pair.Key pair.Value) pair.Value.Schema

          descriptionAttribute pair.Value.Description @ [ $"{pascalCase pair.Key}: {fieldType}" ]
          |> List.map (fun line -> "  " + line))
        |> String.concat "\n"

      [ "[<CLIMutable>]" ] @ descriptionAttribute objectSchema.Description @ [ $"type {typeName} = {{\n{fields}\n}}" ]
      |> String.concat "\n"
    | _ -> $"""type {typeName} = {typeCode typeName "" true schema}"""

  let private renderNestedObject typeName objectSchema =
    let record = renderRecord typeName (Object objectSchema)
    let parser = renderObjectParser typeName objectSchema |> indent 4

    $"""{record}

module {typeName} =
  let parser =
{parser}"""

  let render options schemaHash schemaJson schema =
    let nestedDefinitions =
      nestedObjects options schema
      |> List.map (fun (_, typeName, objectSchema) -> renderNestedObject typeName objectSchema)

    let parser =
      match schema with
      | Object objectSchema -> renderObjectParser options.TypeName objectSchema
      | _ -> parserCode options.TypeName "" schema

    let root =
      $"""{renderRecord options.TypeName schema}

module {options.ModuleName} =
  let schemaHash = "{schemaHash}"

  let schemaJson = {escapeString schemaJson}

  let parser =
{indent 4 parser}

  let contract =
    JsonContract.create schemaHash schemaJson parser"""

    let body = nestedDefinitions @ [ root ] |> String.concat "\n\n"

    $"""// <auto-generated>
// Generated by SelectView.FSharp.JsonSchemaCodeGen from a JSON Schema file.
// Do not edit by hand: change the schema and rebuild.
// </auto-generated>
namespace {options.Namespace}

open SelectView.FSharp.JsonSchemaCodeGen.JsonContracts

{body}
"""

/// The schema hash: SHA-256 of a canonical form of the parsed schema (in the spirit of Avro's Parsing
/// Canonical Form). It keeps only what the generated parser checks, so annotations (title, description, $schema),
/// whitespace, key order, the order of required, enum and type, and number spelling (1, 1.0, 1e0) do not change it.
module private SchemaHash =
  let private node (pairs: (string * JsonNode | null) list) : JsonNode =
    JsonObject(pairs |> List.sortBy fst |> List.map KeyValuePair) :> JsonNode

  let private array (items: (JsonNode | null) seq) : JsonNode = JsonArray(Seq.toArray items) :> JsonNode

  let private string (value: string) : JsonNode | null = JsonValue.Create value
  let private bool (value: bool) : JsonNode | null = JsonValue.Create value
  let private int (value: int) : JsonNode | null = JsonValue.Create value

  // decimal keeps trailing zeros (1.0M); writing it without them makes 1, 1.0 and 1e0 equal.
  let private decimal (value: decimal) : JsonNode | null =
    let text = value.ToString("0.############################", CultureInfo.InvariantCulture)
    JsonValue.Create(Decimal.Parse(text, CultureInfo.InvariantCulture))

  let private optional name toNode value =
    value |> Option.map (fun value -> name, toNode value) |> Option.toList

  // Defaults are validated, so every number fits in a decimal.
  let rec private value (json: JsonElement) : JsonNode | null =
    match json.ValueKind with
    | JsonValueKind.Object -> node [ for property in json.EnumerateObject() -> property.Name, value property.Value ]
    | JsonValueKind.Array -> array [ for item in json.EnumerateArray() -> value item ]
    | JsonValueKind.Number -> decimal (json.GetDecimal())
    | JsonValueKind.Null -> null
    | _ -> JsonValue.Create json

  let rec private schemaNode nullable schema : JsonNode =
    let typed name pairs =
      node ([ "type", string name; "nullable", bool nullable ] @ pairs)

    match schema with
    | Nullable inner -> schemaNode true inner
    | String constraints ->
      typed "string" [
        yield! optional "minLength" int constraints.MinLength
        yield! optional "maxLength" int constraints.MaxLength
        yield! optional "pattern" string constraints.Pattern
        yield! optional "enum" (List.distinct >> List.sort >> List.map string >> array) constraints.Enum
        yield! optional "format" (StringFormat.keyword >> string) constraints.Format
      ]
    | Integer bounds ->
      typed "integer" [
        yield! optional "minimum" int bounds.Minimum
        yield! optional "maximum" int bounds.Maximum
      ]
    | Number bounds ->
      typed "number" [
        yield! optional "minimum" decimal bounds.Minimum
        yield! optional "maximum" decimal bounds.Maximum
      ]
    | Boolean -> typed "boolean" []
    | Array arraySchema ->
      typed "array" [
        "items", schemaNode false arraySchema.Items
        yield! optional "minItems" int arraySchema.MinItems
        yield! optional "maxItems" int arraySchema.MaxItems
      ]
    | Object objectSchema ->
      typed "object" [
        "additionalProperties", bool objectSchema.AdditionalProperties
        "required", array (objectSchema.Required |> Seq.map string)
        "properties",
        node [
          for pair in objectSchema.Properties ->
            pair.Key,
            node [ "schema", schemaNode false pair.Value.Schema; yield! optional "default" value pair.Value.Default ]
        ]
      ]

  let compute schema =
    let canonical = (schemaNode false schema).ToJsonString()
    let hash = SHA256.HashData(Encoding.UTF8.GetBytes canonical) |> Convert.ToHexStringLower
    $"sha256:{hash}"

/// Turns a JSON Schema document into F# source code, or into a validator at run time.
module JsonSchemaCodeGen =
  /// Parses a schema that the generator supports. Every failure, including invalid UTF-16 escapes
  /// and duplicate keys, is a GeneratorError, so generate, compileValidator and computeSchemaHash never throw.
  let private parse (schemaJson: string) =
    try
      use document = JsonDocument.Parse(schemaJson, JsonDocumentOptions(AllowDuplicateProperties = false))
      SchemaParser.parse document.RootElement
    with
    | :? JsonException as ex -> Error(InvalidSchema ex.Message)
    | :? InvalidOperationException as ex -> Error(UnsupportedSchemaShape("$", ex.Message))

  // CR and CRLF only appear between JSON tokens (they must be escaped inside strings), so this is lossless.
  let private normalizeLineEndings (schemaJson: string) =
    schemaJson.Replace("\r\n", "\n").Replace('\r', '\n')

  /// Generates F# records, parsers and a JsonContract from a JSON Schema document.
  /// Fails on any keyword or shape that the generator does not support.
  /// The embedded schemaJson is the schema text with line endings normalized to LF.
  let generate options (schemaJson: string) = Result.result {
    let! schema = parse schemaJson
    do! Renderer.validate options schema
    return Renderer.render options (SchemaHash.compute schema) (normalizeLineEndings schemaJson) schema
  }

  /// The schemaHash that generate would emit for this schema. Rejects the same schemas as generate,
  /// except property names that generate F# identifier errors or collisions, and nested type names
  /// that collide. A lone surrogate escape is rejected only where the parser decodes the string, so
  /// one in an ignored annotation such as "$schema" does not fail.
  let computeSchemaHash (schemaJson: string) = parse schemaJson |> Result.map SchemaHash.compute

  /// A contract that validates JSON against the schema at run time, with the same rules, paths and messages
  /// as the parser that generate emits. Its SchemaJson is the schema text with line endings normalized to LF,
  /// like the one generate embeds. Property names need not be valid F# identifiers and may collide once
  /// turned into identifiers, since no code is generated.
  let compileValidator (schemaJson: string) : Result<JsonContracts.JsonContract<unit>, GeneratorError> =
    parse schemaJson
    |> Result.map (fun schema ->
      JsonContracts.JsonContract.create
        (SchemaHash.compute schema)
        (normalizeLineEndings schemaJson)
        (SchemaValidator.parser schema))
