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
  Properties: Map<string, SchemaType>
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
}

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

module private SchemaParser =
  let private commonKeywords = Set.ofList [ "$schema"; "title"; "description"; "type" ]

  // A keyword is accepted only on the type it constrains, so it can never be silently ignored.
  let private keywordsByType =
    Map.ofList [
      "object", Set.ofList [ "properties"; "required"; "additionalProperties" ]
      "string", Set.ofList [ "enum"; "minLength"; "maxLength"; "pattern" ]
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

  let rec parse path (element: JsonElement) =
    if element.ValueKind <> JsonValueKind.Object then
      Error(UnsupportedSchemaShape(path, "Expected a schema object."))
    else
      Result.result {
        do! ensureKnownKeywords element
        let! schemaType, nullable = schemaTypes path element
        do! ensureKeywordsApply path schemaType element
        let! parsed = parseNonNullable path schemaType nullable element
        return if nullable then Nullable parsed else parsed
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
              parse $"{path}.properties.{property.Name}" property.Value
              |> Result.map (fun schema -> Map.add property.Name schema state))
            Map.empty
        | Some _ -> Error(UnsupportedSchemaShape($"{path}.properties", "Expected an object."))

      match required |> Seq.tryFind (properties.ContainsKey >> not) with
      | Some name ->
        return!
          Error(UnsupportedSchemaShape($"{path}.required", $"Required property '{name}' is not defined in properties."))
      | None ->
        return
          Object {
            Required = required
            AdditionalProperties = additionalProperties
            Properties = properties
          }

    | "string" ->
      let! enum = enumValues path nullable element
      let! minLength = nonNegative path "minLength" element
      let! maxLength = nonNegative path "maxLength" element
      do! ordered path "minLength" "maxLength" minLength maxLength
      let! pattern = Json.stringValue path "pattern" element
      do! validPattern path pattern

      return
        String {
          MinLength = minLength
          MaxLength = maxLength
          Pattern = pattern
          Enum = enum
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
        | Some items -> parse $"{path}.items" items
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

module private Renderer =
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
      |> List.collect (fun pair -> below $"{path}.properties.{pair.Key}" typeName pair.Key pair.Value)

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

    if objectSchema.AdditionalProperties then
      Error(UnsupportedSchemaShape(path, "Generated object parsers require additionalProperties=false."))
    elif properties.IsEmpty then
      Error(UnsupportedSchemaShape(path, "Generated object parsers require at least one property."))
    else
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

  // Missing and null are different in JSON Schema: only a nullable type accepts an explicit null.
  let private fieldParserCode parentTypeName (required: bool) name schema =
    match required, schema with
    | true, _ -> $"Field.required {escapeString name} ({parserCode parentTypeName name schema})"
    | false, Nullable inner -> $"Field.optionalNullable {escapeString name} ({parserCode parentTypeName name inner})"
    | false, _ -> $"Field.optional {escapeString name} ({parserCode parentTypeName name schema})"

  let private renderObjectParser typeName (objectSchema: ObjectSchema) =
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

  let private renderRecord typeName schema =
    match schema with
    | Object objectSchema ->
      let fields =
        objectSchema.Properties
        |> Seq.map (fun pair ->
          let required = objectSchema.Required.Contains(pair.Key)
          $"  {pascalCase pair.Key}: {typeCode typeName pair.Key required pair.Value}")
        |> String.concat "\n"

      $"[<CLIMutable>]\ntype {typeName} = {{\n{fields}\n}}"
    | _ -> $"""type {typeName} = {typeCode typeName "" true schema}"""

  let private renderNestedObject typeName objectSchema =
    let record = renderRecord typeName (Object objectSchema)
    let parser = renderObjectParser typeName objectSchema |> indent 4

    $"""{record}

module {typeName} =
  let parser =
{parser}"""

  let render options schemaHash schema =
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

  let parser =
{indent 4 parser}

  let contract =
    JsonContract.create schemaHash parser"""

    let body = nestedDefinitions @ [ root ] |> String.concat "\n\n"

    $"""// <auto-generated>
// Generated by SelectView.FSharp.JsonSchemaCodeGen from a JSON Schema file.
// Do not edit by hand: change the schema and rebuild.
// </auto-generated>
namespace {options.Namespace}

open SelectView.FSharp.JsonSchemaCodeGen.JsonContracts

{body}
"""

/// Turns a JSON Schema document into F# source code.
module JsonSchemaCodeGen =
  let rec private canonicalize (node: JsonNode) : JsonNode =
    match node with
    | :? JsonObject as obj ->
      let canonical = JsonObject()

      obj
      |> Seq.sortBy (fun pair -> pair.Key)
      |> Seq.iter (fun pair ->
        let value =
          match pair.Value with
          | Null -> null
          | NonNull value -> canonicalize value

        canonical[pair.Key] <- value)

      canonical :> JsonNode
    | :? JsonArray as arr ->
      arr
      |> Seq.map (function
        | Null -> null
        | NonNull value -> canonicalize value)
      |> Seq.toArray
      |> JsonArray
      :> JsonNode
    | :? JsonValue as value -> value.DeepClone()
    | _ -> invalidOp $"Unsupported JSON node '{node.GetType().FullName}'."

  let private canonicalJson (schemaJson: string) =
    match JsonNode.Parse(schemaJson) with
    | Null -> invalidOp "Schema JSON is empty."
    | NonNull node -> (canonicalize node).ToJsonString(JsonSerializerOptions(WriteIndented = false))

  let private schemaHash (schemaJson: string) =
    use sha = SHA256.Create()
    let bytes = Encoding.UTF8.GetBytes(canonicalJson schemaJson)

    let hash =
      sha.ComputeHash(bytes)
      |> Convert.ToHexString
      |> fun value -> value.ToLowerInvariant()

    $"sha256:{hash}"

  /// Generates F# records, parsers and a JsonContract from a JSON Schema document.
  /// Fails on any keyword or shape that the generator does not support.
  let generate options (schemaJson: string) =
    try
      use document = JsonDocument.Parse(schemaJson)

      Result.result {
        let! schema = SchemaParser.parse "$" document.RootElement
        do! Renderer.validate options schema
        return Renderer.render options (schemaHash schemaJson) schema
      }
    with
    | :? JsonException as ex -> Error(InvalidSchema ex.Message)
    | :? InvalidOperationException as ex -> Error(UnsupportedSchemaShape("$", ex.Message))
