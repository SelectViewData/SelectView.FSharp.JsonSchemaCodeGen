namespace SelectView.FSharp.JsonSchemaCodeGen

open System
open System.Globalization
open System.Text.Json
open System.Text.RegularExpressions

/// Runtime for parsers generated from JSON Schema: typed parsers that validate and build F# values in one pass.
module JsonContracts =

  /// The kind of a validation failure.
  type JsonContractErrorCode =
    | ExpectedObject
    | ExpectedString
    | ExpectedInteger
    | ExpectedNumber
    | ExpectedBoolean
    | ExpectedArray
    | Required
    | UnknownProperty
    | Minimum
    | Maximum
    | MinLength
    | MaxLength
    | MinItems
    | MaxItems
    | Pattern
    | EnumValue
    | InvalidFormat
    | MalformedJson

  /// One validation failure. Path is a JSON path such as "$.settings.batchSize" or "$.items[2]".
  type JsonContractError = {
    Path: string
    Code: JsonContractErrorCode
    Message: string
  }

  /// Parses a JsonElement at a JSON path into a value, or returns every error found.
  type JsonParser<'T> = { Parse: string -> JsonElement -> Result<'T, JsonContractError list> }

  /// Parses one or more properties of a JSON object. Names lists the properties it reads.
  type FieldParser<'T> = {
    Names: string list
    Parse: string -> JsonElement -> Result<'T, JsonContractError list>
  }

  /// A parser together with the JSON Schema it was generated from.
  type JsonContract<'T> = {
    /// SHA-256 of the canonical form of the schema: annotations and formatting do not change it.
    SchemaHash: string
    /// The schema text, annotations included, with line endings normalized to LF. Empty for a contract
    /// written by hand without a schema file: JsonContract.create schemaHash schemaJson parser.
    SchemaJson: string
    Parser: JsonParser<'T>
  }

  module private Error =
    let private fieldName (path: string) =
      match path with
      | "$" -> "Root value"
      | _ ->
        match path.LastIndexOf('.') with
        | -1 -> path
        | index -> path.Substring(index + 1)

    let create (path: string) code (message: string) = {
      Path = path
      Code = code
      Message = message
    }

    let expected path code expected =
      let name = fieldName path
      create path code $"{name} must be {expected}."

    let required path =
      let name = fieldName path
      create path JsonContractErrorCode.Required $"{name} is required."

    let unknownProperty path =
      let name = fieldName path
      create path JsonContractErrorCode.UnknownProperty $"{name} is not allowed."

    let minimum path minimum =
      let name = fieldName path
      create path JsonContractErrorCode.Minimum $"{name} must be greater than or equal to {minimum}."

    let maximum path maximum =
      let name = fieldName path
      create path JsonContractErrorCode.Maximum $"{name} must be less than or equal to {maximum}."

    let minLength path minLength =
      let name = fieldName path
      create path JsonContractErrorCode.MinLength $"{name} must have at least {minLength} characters."

    let maxLength path maxLength =
      let name = fieldName path
      create path JsonContractErrorCode.MaxLength $"{name} must have at most {maxLength} characters."

    let minItems path minItems =
      let name = fieldName path
      create path JsonContractErrorCode.MinItems $"{name} must contain at least {minItems} items."

    let maxItems path maxItems =
      let name = fieldName path
      create path JsonContractErrorCode.MaxItems $"{name} must contain at most {maxItems} items."

    let pattern path =
      let name = fieldName path
      create path JsonContractErrorCode.Pattern $"{name} has an invalid format."

    let enumValue path =
      let name = fieldName path
      create path JsonContractErrorCode.EnumValue $"{name} has an unsupported value."

    let invalidFormat path expected =
      let name = fieldName path
      create path JsonContractErrorCode.InvalidFormat $"{name} must be {expected}."

  module private Path =
    let property parent name =
      if parent = "$" then $"$.{name}" else $"{parent}.{name}"

    let array parent index = $"{parent}[{index}]"

  module private Result =
    let bind f result =
      match result with
      | Ok value -> f value
      | Error error -> Error error

  /// Parsers for JSON value kinds.
  module Json =
    let string: JsonParser<string> = {
      Parse =
        fun path json ->
          match json.ValueKind with
          | JsonValueKind.String ->
            match json.GetString() with
            | Null -> Error [ Error.expected path JsonContractErrorCode.ExpectedString "a string" ]
            | NonNull value -> Ok value
          | _ -> Error [ Error.expected path JsonContractErrorCode.ExpectedString "a string" ]
    }

    /// JSON Schema "integer": any number with a zero fractional part (1 and 1.0 both match) within the int range.
    let int32: JsonParser<int> = {
      Parse =
        fun path json ->
          let mutable value = 0
          let mutable number = 0M

          if json.ValueKind <> JsonValueKind.Number then
            Error [ Error.expected path JsonContractErrorCode.ExpectedInteger "an integer" ]
          elif json.TryGetInt32(&value) then
            Ok value
          elif
            json.TryGetDecimal(&number)
            && Decimal.Truncate number = number
            && number >= decimal Int32.MinValue
            && number <= decimal Int32.MaxValue
          then
            Ok(int number)
          else
            Error [
              Error.expected
                path
                JsonContractErrorCode.ExpectedInteger
                $"an integer between {Int32.MinValue} and {Int32.MaxValue}"
            ]
    }

    let decimal: JsonParser<decimal> = {
      Parse =
        fun path json ->
          if json.ValueKind <> JsonValueKind.Number then
            Error [ Error.expected path JsonContractErrorCode.ExpectedNumber "a number" ]
          else
            let mutable value = 0M

            if json.TryGetDecimal(&value) then
              Ok value
            else
              Error [ Error.expected path JsonContractErrorCode.ExpectedNumber "a number" ]
    }

    let bool: JsonParser<bool> = {
      Parse =
        fun path json ->
          match json.ValueKind with
          | JsonValueKind.True -> Ok true
          | JsonValueKind.False -> Ok false
          | _ -> Error [ Error.expected path JsonContractErrorCode.ExpectedBoolean "a boolean" ]
    }

    let array (itemParser: JsonParser<'T>) : JsonParser<'T list> = {
      Parse =
        fun path json ->
          if json.ValueKind <> JsonValueKind.Array then
            Error [ Error.expected path JsonContractErrorCode.ExpectedArray "an array" ]
          else
            let values = ResizeArray<'T>()
            let errors = ResizeArray<JsonContractError>()

            for index, item in json.EnumerateArray() |> Seq.indexed do
              match itemParser.Parse (Path.array path index) item with
              | Ok value -> values.Add value
              | Error itemErrors -> errors.AddRange itemErrors

            if errors.Count = 0 then
              Ok(List.ofSeq values)
            else
              Error(List.ofSeq errors)
    }

    let nullable (parser: JsonParser<'T>) : JsonParser<'T option> = {
      Parse =
        fun path json ->
          if json.ValueKind = JsonValueKind.Null then
            Ok None
          else
            parser.Parse path json |> Result.map Some
    }

    let map (mapping: 'T -> 'U) (parser: JsonParser<'T>) : JsonParser<'U> = {
      Parse = fun path json -> parser.Parse path json |> Result.map mapping
    }

  /// Constraints that narrow a parser. Each one runs only when the parser before it succeeds.
  module Constraint =
    // JSON Schema measures string length in Unicode code points, not UTF-16 code units.
    let private codePoints (value: string) =
      let mutable count = 0

      for _ in value.EnumerateRunes() do
        count <- count + 1

      count

    let minimum minimum (parser: JsonParser<int>) : JsonParser<int> = {
      Parse =
        fun path json ->
          parser.Parse path json
          |> Result.bind (fun value ->
            if value < minimum then
              Error [ Error.minimum path minimum ]
            else
              Ok value)
    }

    let maximum maximum (parser: JsonParser<int>) : JsonParser<int> = {
      Parse =
        fun path json ->
          parser.Parse path json
          |> Result.bind (fun value ->
            if value > maximum then
              Error [ Error.maximum path maximum ]
            else
              Ok value)
    }

    let decimalMinimum minimum (parser: JsonParser<decimal>) : JsonParser<decimal> = {
      Parse =
        fun path json ->
          parser.Parse path json
          |> Result.bind (fun value ->
            if value < minimum then
              Error [ Error.minimum path minimum ]
            else
              Ok value)
    }

    let decimalMaximum maximum (parser: JsonParser<decimal>) : JsonParser<decimal> = {
      Parse =
        fun path json ->
          parser.Parse path json
          |> Result.bind (fun value ->
            if value > maximum then
              Error [ Error.maximum path maximum ]
            else
              Ok value)
    }

    let minLength minLength (parser: JsonParser<string>) : JsonParser<string> = {
      Parse =
        fun path json ->
          parser.Parse path json
          |> Result.bind (fun value ->
            if codePoints value < minLength then
              Error [ Error.minLength path minLength ]
            else
              Ok value)
    }

    let maxLength maxLength (parser: JsonParser<string>) : JsonParser<string> = {
      Parse =
        fun path json ->
          parser.Parse path json
          |> Result.bind (fun value ->
            if codePoints value > maxLength then
              Error [ Error.maxLength path maxLength ]
            else
              Ok value)
    }

    let pattern pattern (parser: JsonParser<string>) : JsonParser<string> =
      let regex = Regex(pattern, RegexOptions.CultureInvariant ||| RegexOptions.Compiled, TimeSpan.FromMilliseconds 100.0)

      {
        Parse =
          fun path json ->
            parser.Parse path json
            |> Result.bind (fun value ->
              try
                if regex.IsMatch value then
                  Ok value
                else
                  Error [ Error.pattern path ]
              with :? RegexMatchTimeoutException ->
                Error [ Error.pattern path ])
      }

    let oneOf values (parser: JsonParser<string>) : JsonParser<string> =
      let allowed = Set.ofList values

      {
        Parse =
          fun path json ->
            parser.Parse path json
            |> Result.bind (fun value ->
              if allowed.Contains value then
                Ok value
              else
                Error [ Error.enumValue path ])
      }

    let minItems minItems (parser: JsonParser<'T list>) : JsonParser<'T list> = {
      Parse =
        fun path json ->
          parser.Parse path json
          |> Result.bind (fun values ->
            if values.Length < minItems then
              Error [ Error.minItems path minItems ]
            else
              Ok values)
    }

    let maxItems maxItems (parser: JsonParser<'T list>) : JsonParser<'T list> = {
      Parse =
        fun path json ->
          parser.Parse path json
          |> Result.bind (fun values ->
            if values.Length > maxItems then
              Error [ Error.maxItems path maxItems ]
            else
              Ok values)
    }

  module private Rfc3339 =
    let private regex (pattern: string) =
      Regex($"^{pattern}\\z", RegexOptions.CultureInvariant ||| RegexOptions.Compiled)

    let private fullDate = "(?<year>[0-9]{4})-(?<month>[0-9]{2})-(?<day>[0-9]{2})"
    let private partialTime = "(?<hour>[0-9]{2}):(?<minute>[0-9]{2}):(?<second>[0-9]{2})(?:\\.(?<fraction>[0-9]+))?"
    let private timeOffset = "(?:[Zz]|(?<sign>[+-])(?<offsetHour>[0-9]{2}):(?<offsetMinute>[0-9]{2}))"

    let private dateRegex = regex fullDate
    let private timeRegex = regex (partialTime + timeOffset)
    let private dateTimeRegex = regex (fullDate + "[Tt]" + partialTime + timeOffset)

    let private number (m: Match) (name: string) =
      Int32.Parse(m.Groups[name].Value, CultureInfo.InvariantCulture)

    let private date (m: Match) =
      let year, month, day = number m "year", number m "month", number m "day"

      if year >= 1 && month >= 1 && month <= 12 && day >= 1 && day <= DateTime.DaysInMonth(year, month) then
        Some(DateOnly(year, month, day))
      else
        None

    // Digits after the seventh are below the 100 ns tick resolution of .NET and are truncated.
    let private time (m: Match) =
      let hour, minute, second = number m "hour", number m "minute", number m "second"
      let fraction = m.Groups["fraction"].Value

      if hour <= 23 && minute <= 59 && second <= 59 then
        let ticks =
          if fraction = "" then 0L else Int64.Parse((fraction + "000000").Substring(0, 7), CultureInfo.InvariantCulture)

        Some(TimeOnly(TimeSpan(hour, minute, second).Ticks + ticks))
      else
        None

    // DateTimeOffset holds offsets up to ±14:00, the range of real time zones.
    let private offset (m: Match) =
      if m.Groups["sign"].Success then
        let hours, minutes = number m "offsetHour", number m "offsetMinute"
        let offset = TimeSpan(hours, minutes, 0)

        if minutes <= 59 && offset <= TimeSpan.FromHours 14.0 then
          Some(if m.Groups["sign"].Value = "-" then offset.Negate() else offset)
        else
          None
      else
        Some TimeSpan.Zero

    let parseDate value =
      let m = dateRegex.Match value
      if m.Success then date m else None

    /// RFC 3339 full-time, limited to a zero offset (Z, +00:00 or -00:00): a TimeOnly has no offset to keep.
    let parseTime value =
      let m = timeRegex.Match value

      if m.Success then
        match time m, offset m with
        | Some time, Some offset when offset = TimeSpan.Zero -> Some time
        | _ -> None
      else
        None

    let parseDateTime value =
      let m = dateTimeRegex.Match value

      if m.Success then
        match date m, time m, offset m with
        | Some date, Some time, Some offset ->
          try
            Some(DateTimeOffset(date.ToDateTime time, offset))
          with :? ArgumentOutOfRangeException ->
            None
        | _ -> None
      else
        None

  /// Converters from a validated JSON string to a .NET type, for the JSON Schema "format" keyword.
  /// String constraints (minLength, pattern, enum, ...) go before them, so they check the raw string.
  module Format =
    let private convert expected (tryParse: string -> 'T option) (parser: JsonParser<string>) : JsonParser<'T> = {
      Parse =
        fun path json ->
          parser.Parse path json
          |> Result.bind (fun value ->
            match tryParse value with
            | Some converted -> Ok converted
            | None -> Error [ Error.invalidFormat path expected ])
    }

    let private uuidRegex =
      Regex("^[0-9a-fA-F]{8}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{12}\\z", RegexOptions.Compiled)

    // RFC 3986: a scheme, then only unreserved, reserved and valid percent-encoded characters.
    let private uriRegex =
      Regex(
        "^(?<scheme>[A-Za-z][A-Za-z0-9+.-]*):(?:[A-Za-z0-9\\-._~:/?#\\[\\]@!$&'()*+,;=]|%[0-9A-Fa-f]{2})*\\z",
        RegexOptions.Compiled
      )

    /// "uuid": 8-4-4-4-12 hexadecimal digits (RFC 9562), no braces or whitespace.
    let uuid parser =
      convert "a UUID (8-4-4-4-12 hexadecimal digits)" (fun value ->
        if uuidRegex.IsMatch value then Some(Guid.Parse value) else None) parser

    /// "date-time": RFC 3339 date-time with a time zone offset.
    let dateTime parser =
      convert "an RFC 3339 date-time with a time zone offset" Rfc3339.parseDateTime parser

    /// "date": RFC 3339 full-date (YYYY-MM-DD).
    let date parser =
      convert "an RFC 3339 date (YYYY-MM-DD)" Rfc3339.parseDate parser

    /// "time": RFC 3339 full-time in UTC (HH:MM:SS[.frac] followed by Z, +00:00 or -00:00).
    let time parser =
      convert "an RFC 3339 time in UTC (HH:MM:SS[.frac]Z)" Rfc3339.parseTime parser

    /// "uri": an absolute RFC 3986 URI with a scheme.
    let uri parser =
      convert "an absolute URI" (fun value ->
        let m = uriRegex.Match value

        // The scheme check rejects strings that Uri reads as implicit file paths, such as "C:/x".
        match m.Success, Uri.TryCreate(value, UriKind.Absolute) with
        | true, (true, NonNull uri) when
          String.Equals(uri.Scheme, m.Groups["scheme"].Value, StringComparison.OrdinalIgnoreCase)
          ->
          Some uri
        | _ -> None) parser

  /// Object property parsers.
  module Field =
    let private tryGetProperty (name: string) (json: JsonElement) =
      let mutable value = Unchecked.defaultof<JsonElement>

      if json.TryGetProperty(name, &value) then
        Some value
      else
        None

    let required name (parser: JsonParser<'T>) : FieldParser<'T> = {
      Names = [ name ]
      Parse =
        fun path json ->
          let propertyPath = Path.property path name

          match tryGetProperty name json with
          | Some value -> parser.Parse propertyPath value
          | None -> Error [ Error.required propertyPath ]
    }

    /// A property that may be missing (None). A present value, including an explicit null, goes to the parser,
    /// so a non-nullable parser rejects null.
    let optional name (parser: JsonParser<'T>) : FieldParser<'T option> = {
      Names = [ name ]
      Parse =
        fun path json ->
          match tryGetProperty name json with
          | Some value -> parser.Parse (Path.property path name) value |> Result.map Some
          | None -> Ok None
    }

    /// A property that may be missing or null; both give None.
    let optionalNullable name (parser: JsonParser<'T>) : FieldParser<'T option> =
      let nullable = Json.nullable parser

      {
        Names = [ name ]
        Parse =
          fun path json ->
            match tryGetProperty name json with
            | Some value -> nullable.Parse (Path.property path name) value
            | None -> Ok None
      }

    /// A property that may be missing (defaultValue). A present value, including an explicit null, goes to the parser.
    let optionalWithDefault name defaultValue (parser: JsonParser<'T>) : FieldParser<'T> = {
      Names = [ name ]
      Parse =
        fun path json ->
          match tryGetProperty name json with
          | Some value -> parser.Parse (Path.property path name) value
          | None -> Ok defaultValue
    }

  module private ObjectRuntime =
    let ensureObject path (json: JsonElement) =
      if json.ValueKind = JsonValueKind.Object then
        Ok()
      else
        Error [ Error.expected path JsonContractErrorCode.ExpectedObject "an object" ]

    let unknownPropertyErrors path (allowed: Set<string>) (json: JsonElement) =
      json.EnumerateObject()
      |> Seq.choose (fun property ->
        if allowed.Contains property.Name then
          None
        else
          Some(Error.unknownProperty (Path.property path property.Name)))
      |> Seq.toList

  /// The JsonObject.parse computation expression. Combine fields with let! and and! to collect every field error;
  /// properties that no field reads are reported as UnknownProperty.
  module JsonObject =
    type JsonObjectParserBuilder() =
      member _.MergeSources(left: FieldParser<'A>, right: FieldParser<'B>) : FieldParser<'A * 'B> = {
        Names = left.Names @ right.Names
        Parse =
          fun path json ->
            let leftResult = left.Parse path json
            let rightResult = right.Parse path json

            match leftResult, rightResult with
            | Ok left, Ok right -> Ok(left, right)
            | _ ->
              let errors = ResizeArray<JsonContractError>()

              match leftResult with
              | Error leftErrors -> errors.AddRange leftErrors
              | Ok _ -> ()

              match rightResult with
              | Error rightErrors -> errors.AddRange rightErrors
              | Ok _ -> ()

              Error(List.ofSeq errors)
      }

      member _.BindReturn(source: FieldParser<'T>, binder: 'T -> 'R) : FieldParser<'R> = {
        Names = source.Names
        Parse = fun path json -> source.Parse path json |> Result.map binder
      }

      member _.Run(source: FieldParser<'T>) : JsonParser<'T> =
        let allowed = Set.ofList source.Names

        {
          Parse =
            fun path json ->
              match ObjectRuntime.ensureObject path json with
              | Error errors -> Error errors
              | Ok() ->
                let result = source.Parse path json
                let unknownErrors = ObjectRuntime.unknownPropertyErrors path allowed json

                match result, unknownErrors with
                | Ok value, [] -> Ok value
                | _ ->
                  let errors = ResizeArray<JsonContractError>()

                  match result with
                  | Error parseErrors -> errors.AddRange parseErrors
                  | Ok _ -> ()

                  errors.AddRange unknownErrors
                  Error(List.ofSeq errors)
        }

    let parse = JsonObjectParserBuilder()

    /// An object with no properties: {}. Every property is reported as UnknownProperty.
    let empty: JsonParser<unit> = parse.Run { Names = []; Parse = fun _ _ -> Ok() }

  /// Create and run contracts.
  module JsonContract =
    let create schemaHash schemaJson parser : JsonContract<'T> = {
      SchemaHash = schemaHash
      SchemaJson = schemaJson
      Parser = parser
    }

    /// The contract of an object with no properties: {}.
    let emptyObject: JsonContract<unit> =
      create
        "sha256:aec5aa95c7dd7ffbcf71761796d5df3fb15934574006c8b8d068ba0730393fb6"
        """{"type":"object","additionalProperties":false}"""
        JsonObject.empty

    /// Parses a JsonElement. A string or property name with an invalid UTF-16 escape (a lone surrogate
    /// such as "\uD800") gives one MalformedJson error at "$".
    let parse (contract: JsonContract<'T>) (json: JsonElement) : Result<'T, JsonContractError list> =
      try
        contract.Parser.Parse "$" json
      with :? InvalidOperationException as ex when not (ex :? ObjectDisposedException) ->
        Error [ Error.create "$" JsonContractErrorCode.MalformedJson $"Malformed JSON: {ex.Message}" ]

    /// Parses JSON text. Text that is not well-formed JSON, or holds a lone surrogate escape, gives one
    /// MalformedJson error at "$".
    let parseString (contract: JsonContract<'T>) (json: string) : Result<'T, JsonContractError list> =
      try
        use document = JsonDocument.Parse json
        parse contract document.RootElement
      with :? JsonException as ex ->
        Error [ Error.create "$" JsonContractErrorCode.MalformedJson $"Malformed JSON: {ex.Message}" ]
