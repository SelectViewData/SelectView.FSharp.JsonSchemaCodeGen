module SelectView.FSharp.JsonSchemaCodeGen.Tests.JsonContractsTests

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

let private sampleContract = JsonContract.create "sha256:test" sampleParser

let private settingsParser = JsonObject.parse {
  let! batchSize = Field.required "batchSize" (Json.int32 |> Constraint.minimum 1)

  return { BatchSize = batchSize }
}

let private sampleWithSettingsParser = JsonObject.parse {
  let! settings = Field.required "settings" settingsParser

  return { Settings = settings }
}

let private sampleWithSettingsContract =
  JsonContract.create "sha256:nested-test" sampleWithSettingsParser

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
