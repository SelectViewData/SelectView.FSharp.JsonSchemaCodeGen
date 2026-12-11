module SelectView.FSharp.JsonSchemaCodeGen.Tests.JsonContractsTests

open System
open System.Globalization
open System.Text.Json
open SelectView.FSharp.JsonSchemaCodeGen.JsonContracts
open Xunit

[<CLIMutable>]
type private SampleParameters = {
  DurationSeconds: int
  IncludeExport: bool
  ExternalCode: string option
}

[<CLIMutable>]
type private SampleSettings = { BatchSize: int }

[<CLIMutable>]
type private SampleWithSettings = { Settings: SampleSettings }

let private sampleParser = JsonObject.parse {
  let! durationSeconds =
    Field.required "durationSeconds" (Json.int32 |> Constraint.minimum 0 |> Constraint.maximum 600)

  and! includeExport = Field.required "includeExport" Json.bool

  and! externalCode =
    Field.optional
      "externalCode"
      (Json.string
       |> Constraint.minLength 3
       |> Constraint.maxLength 12
       |> Constraint.pattern "^[a-z0-9-]+$")

  return {
    DurationSeconds = durationSeconds
    IncludeExport = includeExport
    ExternalCode = externalCode
  }
}

let private sampleContract = JsonContract.create "sha256:test" "{}" sampleParser

let private settingsParser = JsonObject.parse {
  let! batchSize = Field.required "batchSize" (Json.int32 |> Constraint.minimum 1)

  return { BatchSize = batchSize }
}

let private sampleWithSettingsParser = JsonObject.parse {
  let! settings = Field.required "settings" settingsParser

  return { Settings = settings }
}

let private sampleWithSettingsContract =
  JsonContract.create "sha256:nested-test" "{}" sampleWithSettingsParser

let private parseElement (json: string) : Result<SampleParameters, JsonContractError list> =
  use doc = JsonDocument.Parse(json)
  JsonContract.parse sampleContract doc.RootElement

let private parseNestedElement (json: string) : Result<SampleWithSettings, JsonContractError list> =
  use doc = JsonDocument.Parse(json)
  JsonContract.parse sampleWithSettingsContract doc.RootElement

[<Fact>]
let ``parse validates JSON and returns typed parameters`` () =
  match parseElement """{"durationSeconds":10,"includeExport":true,"externalCode":"abc-123"}""" with
  | Error errors -> failwith $"Expected parsed parameters but got %A{errors}."
  | Ok parameters ->
    Assert.Equal(10, parameters.DurationSeconds)
    Assert.True(parameters.IncludeExport)
    Assert.Equal(Some "abc-123", parameters.ExternalCode)

[<Fact>]
let ``parse returns typed validation errors`` () =
  match parseElement """{"durationSeconds":-1,"includeExport":"yes","unknown":1}""" with
  | Ok parameters -> failwith $"Expected validation errors but got %A{parameters}."
  | Error errors ->
    Assert.Contains(
      {
        Path = "$.durationSeconds"
        Code = JsonContractErrorCode.Minimum
        Message = "durationSeconds must be greater than or equal to 0."
      },
      errors
    )

    Assert.Contains(
      {
        Path = "$.includeExport"
        Code = JsonContractErrorCode.ExpectedBoolean
        Message = "includeExport must be a boolean."
      },
      errors
    )

    Assert.Contains(
      {
        Path = "$.unknown"
        Code = JsonContractErrorCode.UnknownProperty
        Message = "unknown is not allowed."
      },
      errors
    )

[<Fact>]
let ``parse reports required fields`` () =
  match parseElement """{"durationSeconds":1}""" with
  | Ok parameters -> failwith $"Expected validation errors but got %A{parameters}."
  | Error errors ->
    Assert.Contains(
      {
        Path = "$.includeExport"
        Code = JsonContractErrorCode.Required
        Message = "includeExport is required."
      },
      errors
    )

[<Fact>]
let ``parse supports nested object validation`` () =
  match parseNestedElement """{"settings":{"batchSize":0}}""" with
  | Ok parameters -> failwith $"Expected validation errors but got %A{parameters}."
  | Error errors ->
    Assert.Contains(
      {
        Path = "$.settings.batchSize"
        Code = JsonContractErrorCode.Minimum
        Message = "batchSize must be greater than or equal to 1."
      },
      errors
    )

[<Fact>]
let ``array constraints use array-specific error codes`` () =
  let parser = Json.array Json.int32 |> Constraint.minItems 2 |> Constraint.maxItems 3

  use tooShort = JsonDocument.Parse("[1]")

  match parser.Parse "$.items" tooShort.RootElement with
  | Ok values -> failwith $"Expected minItems validation to fail but got %A{values}."
  | Error errors -> Assert.Contains(errors, fun error -> error.Code = JsonContractErrorCode.MinItems)

  use tooLong = JsonDocument.Parse("[1,2,3,4]")

  match parser.Parse "$.items" tooLong.RootElement with
  | Ok values -> failwith $"Expected maxItems validation to fail but got %A{values}."
  | Error errors -> Assert.Contains(errors, fun error -> error.Code = JsonContractErrorCode.MaxItems)

let private parseField (field: FieldParser<'T>) (json: string) =
  use document = JsonDocument.Parse json
  field.Parse "$" document.RootElement

let private errorCodes result =
  match result with
  | Ok value -> failwith $"Expected validation errors but got %A{value}."
  | Error errors -> errors |> List.map (fun error -> error.Path, error.Code)

[<Fact>]
let ``optional field is None when missing and rejects explicit null`` () =
  let field = Field.optional "limit" Json.int32

  Assert.Equal(Ok None, parseField field "{}")
  Assert.Equal(Ok(Some 3), parseField field """{"limit":3}""")
  Assert.Equal<(string * JsonContractErrorCode) list>([ "$.limit", JsonContractErrorCode.ExpectedInteger ], errorCodes (parseField field """{"limit":null}"""))

[<Fact>]
let ``optionalNullable field is None when missing or null`` () =
  let field = Field.optionalNullable "email" Json.string

  Assert.Equal(Ok None, parseField field "{}")
  Assert.Equal(Ok None, parseField field """{"email":null}""")
  Assert.Equal(Ok(Some "a@b.c"), parseField field """{"email":"a@b.c"}""")
  Assert.Equal<(string * JsonContractErrorCode) list>([ "$.email", JsonContractErrorCode.ExpectedString ], errorCodes (parseField field """{"email":1}"""))

[<Fact>]
let ``required nullable field accepts null but not a missing property`` () =
  let field = Field.required "email" (Json.nullable Json.string)

  Assert.Equal(Ok None, parseField field """{"email":null}""")
  Assert.Equal(Ok(Some "a@b.c"), parseField field """{"email":"a@b.c"}""")
  Assert.Equal<(string * JsonContractErrorCode) list>([ "$.email", JsonContractErrorCode.Required ], errorCodes (parseField field "{}"))

[<Fact>]
let ``optional field with default uses the default only when the property is missing`` () =
  let field = Field.optionalWithDefault "limit" 10 Json.int32

  Assert.Equal(Ok 10, parseField field "{}")
  Assert.Equal(Ok 3, parseField field """{"limit":3}""")
  Assert.Equal<(string * JsonContractErrorCode) list>([ "$.limit", JsonContractErrorCode.ExpectedInteger ], errorCodes (parseField field """{"limit":null}"""))

  let nullableField = Field.optionalWithDefault "limit" (Some 10) (Json.nullable Json.int32)
  Assert.Equal(Ok None, parseField nullableField """{"limit":null}""")

[<Fact>]
let ``parseString parses JSON text`` () =
  match JsonContract.parseString sampleContract """{"durationSeconds":10,"includeExport":false}""" with
  | Ok parameters -> Assert.Equal(10, parameters.DurationSeconds)
  | Error errors -> failwith $"Expected parsed parameters but got %A{errors}."

[<Theory>]
[<InlineData("")>]
[<InlineData("{")>]
[<InlineData("{\"durationSeconds\":}")>]
[<InlineData("{} {}")>]
let ``parseString reports malformed JSON as MalformedJson at the root`` (json: string) =
  match JsonContract.parseString sampleContract json with
  | Error [ error ] ->
    Assert.Equal("$", error.Path)
    Assert.Equal(JsonContractErrorCode.MalformedJson, error.Code)
    Assert.StartsWith("Malformed JSON: ", error.Message)
  | other -> failwith $"Expected one MalformedJson error but got %A{other}."

[<Fact>]
let ``parse lets ObjectDisposedException from a disposed document propagate`` () =
  let document = JsonDocument.Parse """{"durationSeconds":10}"""
  let root = document.RootElement
  document.Dispose()
  Assert.Throws<ObjectDisposedException>(fun () -> JsonContract.parse sampleContract root |> ignore) |> ignore

[<Fact>]
let ``errors at the root use a readable message`` () =
  match JsonContract.parseString sampleContract "42" with
  | Error [ error ] ->
    Assert.Equal(
      {
        Path = "$"
        Code = JsonContractErrorCode.ExpectedObject
        Message = "Root value must be an object."
      },
      error
    )
  | other -> failwith $"Expected one ExpectedObject error but got %A{other}."

[<Theory>]
[<InlineData("1", 1)>]
[<InlineData("1.0", 1)>]
[<InlineData("-2e1", -20)>]
[<InlineData("2147483647", 2147483647)>]
let ``int32 accepts every JSON integer in range, including 1.0`` (json: string, expected: int) =
  use document = JsonDocument.Parse json
  Assert.Equal(Ok expected, Json.int32.Parse "$.value" document.RootElement)

[<Theory>]
[<InlineData("1.5")>]
[<InlineData("2147483648")>]
[<InlineData("\"1\"")>]
[<InlineData("null")>]
let ``int32 rejects fractions, out-of-range numbers and other kinds`` (json: string) =
  use document = JsonDocument.Parse json

  Assert.Equal<(string * JsonContractErrorCode) list>(
    [ "$.value", JsonContractErrorCode.ExpectedInteger ],
    errorCodes (Json.int32.Parse "$.value" document.RootElement)
  )

[<Fact>]
let ``string length counts Unicode code points like JSON Schema`` () =
  let parser = Json.string |> Constraint.minLength 2 |> Constraint.maxLength 2
  use emoji = JsonDocument.Parse(JsonSerializer.Serialize "😀😀")
  use single = JsonDocument.Parse(JsonSerializer.Serialize "😀")

  Assert.Equal(Ok "😀😀", parser.Parse "$.value" emoji.RootElement)
  Assert.Equal<(string * JsonContractErrorCode) list>([ "$.value", JsonContractErrorCode.MinLength ], errorCodes (parser.Parse "$.value" single.RootElement))

[<Fact>]
let ``pattern constraint times out unsafe regexes`` () =
  let parser = Json.string |> Constraint.pattern "^(a+)+$"
  let hostileInput = (String.replicate 5000 "a") + "!"
  use document = JsonDocument.Parse(JsonSerializer.Serialize hostileInput)

  match parser.Parse "$.value" document.RootElement with
  | Ok value -> failwith $"Expected pattern validation to fail but got %s{value}."
  | Error errors ->
    Assert.Contains(errors, fun error -> error.Path = "$.value" && error.Code = JsonContractErrorCode.Pattern)

let private parseJson (parser: JsonParser<'T>) (json: string) =
  use document = JsonDocument.Parse json
  parser.Parse "$.value" document.RootElement

let private parseString parser (value: string) = parseJson parser (JsonSerializer.Serialize value)

let private assertInvalidFormat result =
  Assert.Equal<(string * JsonContractErrorCode) list>([ "$.value", JsonContractErrorCode.InvalidFormat ], errorCodes result)

[<Fact>]
let ``Json.map transforms a parsed value and keeps errors`` () =
  let parser = Json.int32 |> Json.map (fun value -> value * 2)
  Assert.Equal(Ok 4, parseJson parser "2")
  Assert.Equal<(string * JsonContractErrorCode) list>([ "$.value", JsonContractErrorCode.ExpectedInteger ], errorCodes (parseJson parser "\"2\""))

[<Fact>]
let ``JsonObject.empty accepts only an empty object`` () =
  Assert.Equal(Ok(), parseJson JsonObject.empty "{}")
  Assert.Equal(Ok(), parseJson JsonObject.empty " { } ")

  Assert.Equal<(string * JsonContractErrorCode) list>(
    [ "$.value.a", JsonContractErrorCode.UnknownProperty; "$.value.b", JsonContractErrorCode.UnknownProperty ],
    errorCodes (parseJson JsonObject.empty """{"a":1,"b":null}""")
  )

  for json in [ "[]"; "null"; "1"; "\"{}\"" ] do
    Assert.Equal<(string * JsonContractErrorCode) list>(
      [ "$.value", JsonContractErrorCode.ExpectedObject ],
      errorCodes (parseJson JsonObject.empty json)
    )

[<Theory>]
[<InlineData("123e4567-e89b-12d3-a456-426614174000")>]
[<InlineData("123E4567-E89B-12D3-A456-426614174000")>]
[<InlineData("00000000-0000-0000-0000-000000000000")>]
let ``Format.uuid accepts 8-4-4-4-12 hexadecimal UUIDs`` (value: string) =
  Assert.Equal(Ok(Guid.Parse value), parseString (Json.string |> Format.uuid) value)

[<Theory>]
[<InlineData("123e4567e89b12d3a456426614174000")>]
[<InlineData("{123e4567-e89b-12d3-a456-426614174000}")>]
[<InlineData("(123e4567-e89b-12d3-a456-426614174000)")>]
[<InlineData(" 123e4567-e89b-12d3-a456-426614174000")>]
[<InlineData("123e4567-e89b-12d3-a456-426614174000 ")>]
[<InlineData("123e4567-e89b-12d3-a456-426614174000\n")>]
[<InlineData("123e4567-e89b-12d3-a456-42661417400g")>]
[<InlineData("123e4567-e89b-12d3-a456-4266141740000")>]
[<InlineData("0x123e4567-e89b-12d3-a456-426614174000")>]
[<InlineData("")>]
let ``Format.uuid rejects other GUID spellings`` (value: string) =
  assertInvalidFormat (parseString (Json.string |> Format.uuid) value)

[<Theory>]
[<InlineData("2024-02-29T13:45:30Z", "2024-02-29T13:45:30.0000000+00:00")>]
[<InlineData("2024-02-29t13:45:30z", "2024-02-29T13:45:30.0000000+00:00")>]
[<InlineData("2024-02-29T13:45:30.5+02:00", "2024-02-29T13:45:30.5000000+02:00")>]
[<InlineData("2024-02-29T13:45:30.123456789-05:30", "2024-02-29T13:45:30.1234567-05:30")>]
[<InlineData("2024-02-29T13:45:30-00:00", "2024-02-29T13:45:30.0000000+00:00")>]
[<InlineData("0001-01-01T00:00:00Z", "0001-01-01T00:00:00.0000000+00:00")>]
[<InlineData("2024-01-01T00:00:00+14:00", "2024-01-01T00:00:00.0000000+14:00")>]
let ``Format.dateTime accepts RFC 3339 date-times with an offset`` (value: string, expected: string) =
  match parseString (Json.string |> Format.dateTime) value with
  | Ok parsed -> Assert.Equal(expected, parsed.ToString("o", CultureInfo.InvariantCulture))
  | Error errors -> failwith $"Expected a date-time but got %A{errors}."

[<Theory>]
[<InlineData("2024-02-29T13:45:30")>]
[<InlineData("2024-02-29 13:45:30Z")>]
[<InlineData("2024-02-29T13:45Z")>]
[<InlineData("2023-02-29T13:45:30Z")>]
[<InlineData("2024-13-01T00:00:00Z")>]
[<InlineData("2024-04-31T00:00:00Z")>]
[<InlineData("2024-01-01T24:00:00Z")>]
[<InlineData("2024-01-01T23:60:00Z")>]
[<InlineData("2024-01-01T23:59:60Z")>]
[<InlineData("2024-01-01T00:00:00.Z")>]
[<InlineData("2024-01-01T00:00:00+0200")>]
[<InlineData("2024-01-01T00:00:00+02")>]
[<InlineData("2024-01-01T00:00:00+14:01")>]
[<InlineData("2024-01-01T00:00:00+02:60")>]
[<InlineData("0000-01-01T00:00:00Z")>]
[<InlineData("0001-01-01T00:00:00+01:00")>]
[<InlineData("2024-1-01T00:00:00Z")>]
[<InlineData("2024-01-01T00:00:00Z\n")>]
[<InlineData("２０２４-01-01T00:00:00Z")>]
let ``Format.dateTime rejects anything else`` (value: string) =
  assertInvalidFormat (parseString (Json.string |> Format.dateTime) value)

[<Fact>]
let ``Format.date accepts RFC 3339 full-dates only`` () =
  let parser = Json.string |> Format.date
  Assert.Equal(Ok(DateOnly(2024, 2, 29)), parseString parser "2024-02-29")
  Assert.Equal(Ok(DateOnly(9999, 12, 31)), parseString parser "9999-12-31")

  for value in [ "2023-02-29"; "2024-02-30"; "2024-00-10"; "0000-01-01"; "2024-2-29"; "2024/02/29"; "2024-02-29T00:00:00Z"; " 2024-02-29"; "20240229" ] do
    assertInvalidFormat (parseString parser value)

[<Theory>]
[<InlineData("09:30:00Z", "09:30:00.0000000")>]
[<InlineData("09:30:00z", "09:30:00.0000000")>]
[<InlineData("23:59:59.9999999+00:00", "23:59:59.9999999")>]
[<InlineData("00:00:00.123456789-00:00", "00:00:00.1234567")>]
let ``Format.time accepts RFC 3339 full-times in UTC`` (value: string, expected: string) =
  match parseString (Json.string |> Format.time) value with
  | Ok parsed -> Assert.Equal(expected, parsed.ToString("o", CultureInfo.InvariantCulture))
  | Error errors -> failwith $"Expected a time but got %A{errors}."

[<Theory>]
[<InlineData("09:30:00")>]
[<InlineData("09:30:00.5")>]
[<InlineData("09:30:00+02:00")>]
[<InlineData("09:30:00-01:00")>]
[<InlineData("09:30Z")>]
[<InlineData("9:30:00Z")>]
[<InlineData("24:00:00Z")>]
[<InlineData("23:59:60Z")>]
[<InlineData("2024-01-01T09:30:00Z")>]
let ``Format.time rejects times without a zero offset`` (value: string) =
  assertInvalidFormat (parseString (Json.string |> Format.time) value)

[<Theory>]
[<InlineData("https://example.com/a/b?c=d#e")>]
[<InlineData("http://user@example.com:8080/a%20b")>]
[<InlineData("urn:isbn:0451450523")>]
[<InlineData("mailto:ops@example.com")>]
[<InlineData("file:///tmp/report.txt")>]
let ``Format.uri accepts absolute URIs`` (value: string) =
  match parseString (Json.string |> Format.uri) value with
  | Ok uri -> Assert.Equal(value, uri.OriginalString)
  | Error errors -> failwith $"Expected a URI but got %A{errors}."

[<Theory>]
[<InlineData("/tmp/report.txt")>]
[<InlineData("relative/path")>]
[<InlineData("//example.com/a")>]
[<InlineData("C:\\temp\\x")>]
[<InlineData("C:/temp/x")>]
[<InlineData("https://example.com/a b")>]
[<InlineData(" https://example.com")>]
[<InlineData("https://example.com/%zz")>]
[<InlineData("https://exa<mple.com")>]
[<InlineData("1http://example.com")>]
[<InlineData("")>]
let ``Format.uri rejects relative references, local paths and invalid characters`` (value: string) =
  assertInvalidFormat (parseString (Json.string |> Format.uri) value)

[<Fact>]
let ``formats run after the string constraints and reject other kinds first`` () =
  let parser = Json.string |> Constraint.pattern "^[0-9a-f-]+$" |> Format.uuid

  Assert.Equal<(string * JsonContractErrorCode) list>(
    [ "$.value", JsonContractErrorCode.Pattern ],
    errorCodes (parseString parser "123E4567-E89B-12D3-A456-426614174000")
  )

  Assert.Equal<(string * JsonContractErrorCode) list>([ "$.value", JsonContractErrorCode.ExpectedString ], errorCodes (parseJson parser "1"))

  match parseString parser "abc-def" with
  | Error [ error ] ->
    Assert.Equal(JsonContractErrorCode.InvalidFormat, error.Code)
    Assert.Equal("value must be a UUID (8-4-4-4-12 hexadecimal digits).", error.Message)
  | other -> failwith $"Expected one InvalidFormat error but got %A{other}."
