/// Tests for the files in Contracts/*.g.fs, which the MSBuild targets regenerate
/// from Contracts/*.schema.json on every build of this project.
module SelectView.FSharp.JsonSchemaCodeGen.Tests.GeneratedContractTests

open System
open System.IO
open SelectView.FSharp.JsonSchemaCodeGen
open SelectView.FSharp.JsonSchemaCodeGen.JsonContracts
open SelectView.FSharp.JsonSchemaCodeGen.Tests.Contracts
open Xunit

let private parse = JsonContract.parseString JobParameters.contract

let private errorsOf json =
  match parse json with
  | Ok value -> failwith $"Expected validation errors but got %A{value}."
  | Error errors -> errors |> List.map (fun error -> error.Path, error.Code)

let private valueOf json =
  match parse json with
  | Ok value -> value
  | Error errors -> failwith $"Expected parsed parameters but got %A{errors}."

/// A valid document with the given extra properties.
let private withProperties (properties: string) =
  """{"companyId":"A","mode":"full","notifyEmail":null,"settings":{"batch-size":1}""" + properties + "}"

[<Theory>]
[<InlineData("job-parameters.schema.json", "JobParameters.g.fs", "JobParameters")>]
[<InlineData("orders.schema.json", "Orders.g.fs", "Orders")>]
let ``checked-in generated source matches the schema`` (schemaFile: string, sourceFile: string, typeName: string) =
  let file name = File.ReadAllText(Path.Combine(AppContext.BaseDirectory, "Contracts", name))

  let options = {
    Namespace = "SelectView.FSharp.JsonSchemaCodeGen.Tests.Contracts"
    TypeName = typeName
    ModuleName = typeName
  }

  match JsonSchemaCodeGen.generate options (file schemaFile) with
  | Error error -> failwith (GeneratorError.message error)
  | Ok expected -> Assert.Equal(expected, file sourceFile)

[<Fact>]
let ``valid JSON parses into the generated records`` () =
  let json =
    """
    {
      "companyId": "ACME-1",
      "mode": "incremental",
      "limit": 100,
      "threshold": 0.75,
      "dryRun": true,
      "notifyEmail": "ops@example.com",
      "tags": ["nightly"],
      "settings": { "batch-size": 50, "notify_email": null },
      "targets": [ { "id": 1, "label": "first" }, { "id": 2 } ]
    }
    """

  Assert.Equal(
    {
      CompanyId = "ACME-1"
      Mode = "incremental"
      Limit = Some 100
      Threshold = Some 0.75M
      DryRun = Some true
      NotifyEmail = Some "ops@example.com"
      Tags = Some [ "nightly" ]
      Settings = { BatchSize = 50; NotifyEmail = None }
      Targets =
        Some [
          { Id = 1; Label = Some "first" }
          { Id = 2; Label = None }
        ]
    },
    valueOf json
  )

[<Fact>]
let ``optional fields can be missing`` () =
  let value = valueOf (withProperties "")
  Assert.Equal(None, value.Limit)
  Assert.Equal(None, value.Threshold)
  Assert.Equal(None, value.Targets)
  Assert.Equal(None, value.Settings.NotifyEmail)

// The four combinations of required/optional and nullable/non-nullable.

[<Fact>]
let ``required non-nullable property rejects missing and null`` () =
  Assert.Contains(("$.companyId", JsonContractErrorCode.Required), errorsOf """{"mode":"full","notifyEmail":null,"settings":{"batch-size":1}}""")

  Assert.Equal<(string * JsonContractErrorCode) list>(
    [ "$.companyId", JsonContractErrorCode.ExpectedString ],
    errorsOf """{"companyId":null,"mode":"full","notifyEmail":null,"settings":{"batch-size":1}}"""
  )

[<Fact>]
let ``optional non-nullable property may be missing but not null`` () =
  Assert.Equal(None, (valueOf (withProperties "")).Limit)
  Assert.Equal(Some 5, (valueOf (withProperties ""","limit":5""")).Limit)

  Assert.Equal<(string * JsonContractErrorCode) list>(
    [ "$.limit", JsonContractErrorCode.ExpectedInteger ],
    errorsOf (withProperties ""","limit":null""")
  )

[<Fact>]
let ``optional nullable property may be missing or null`` () =
  let notifyEmail settings =
    (valueOf ("""{"companyId":"A","mode":"full","notifyEmail":null,"settings":""" + settings + "}")).Settings.NotifyEmail

  Assert.Equal(None, notifyEmail """{"batch-size":1}""")
  Assert.Equal(None, notifyEmail """{"batch-size":1,"notify_email":null}""")
  Assert.Equal(Some "a@b.c", notifyEmail """{"batch-size":1,"notify_email":"a@b.c"}""")

  Assert.Equal(None, (valueOf (withProperties ""","threshold":null""")).Threshold)

[<Fact>]
let ``required nullable property may be null but not missing`` () =
  let document notifyEmail =
    """{"companyId":"A","mode":"full",""" + notifyEmail + """"settings":{"batch-size":1}}"""

  Assert.Equal<(string * JsonContractErrorCode) list>(
    [ "$.notifyEmail", JsonContractErrorCode.Required ],
    errorsOf (document "")
  )

  Assert.Equal(None, (valueOf (document """"notifyEmail":null,""")).NotifyEmail)
  Assert.Equal(Some "a@b.c", (valueOf (document """"notifyEmail":"a@b.c",""")).NotifyEmail)

[<Fact>]
let ``all violations are reported with JSON paths`` () =
  let errors =
    errorsOf
      """
      {
        "companyId": "lower-case",
        "mode": "sometimes",
        "limit": 501,
        "threshold": 2,
        "notifyEmail": 1,
        "tags": ["a", "", "c", "d", "e", "f"],
        "settings": { "batch-size": 0, "extra": true },
        "targets": [ { "id": "x" } ],
        "unknown": 1
      }
      """

  let expected = [
    "$.companyId", JsonContractErrorCode.Pattern
    "$.mode", JsonContractErrorCode.EnumValue
    "$.limit", JsonContractErrorCode.Maximum
    "$.threshold", JsonContractErrorCode.Maximum
    "$.notifyEmail", JsonContractErrorCode.ExpectedString
    "$.tags[1]", JsonContractErrorCode.MinLength
    "$.settings.batch-size", JsonContractErrorCode.Minimum
    "$.settings.extra", JsonContractErrorCode.UnknownProperty
    "$.targets[0].id", JsonContractErrorCode.ExpectedInteger
    "$.unknown", JsonContractErrorCode.UnknownProperty
  ]

  for error in expected do
    Assert.Contains(error, errors)

[<Fact>]
let ``required fields and wrong root kind are reported`` () =
  let errors = errorsOf "{}"
  Assert.Contains(("$.companyId", JsonContractErrorCode.Required), errors)
  Assert.Contains(("$.mode", JsonContractErrorCode.Required), errors)
  Assert.Contains(("$.notifyEmail", JsonContractErrorCode.Required), errors)
  Assert.Contains(("$.settings", JsonContractErrorCode.Required), errors)

  match parse "[]" with
  | Error [ error ] ->
    Assert.Equal("$", error.Path)
    Assert.Equal(JsonContractErrorCode.ExpectedObject, error.Code)
    Assert.Equal("Root value must be an object.", error.Message)
  | other -> failwith $"Expected one ExpectedObject error but got %A{other}."

[<Fact>]
let ``malformed JSON text gives MalformedJson`` () =
  Assert.Equal<(string * JsonContractErrorCode) list>([ "$", JsonContractErrorCode.MalformedJson ], errorsOf """{"companyId":""")

[<Fact>]
let ``array item count constraints apply`` () =
  Assert.Equal<(string * JsonContractErrorCode) list>(
    [ "$.targets", JsonContractErrorCode.MinItems ],
    errorsOf (withProperties ""","targets":[]""")
  )

[<Fact>]
let ``contract carries the schema hash`` () =
  Assert.Equal(JobParameters.schemaHash, JobParameters.contract.SchemaHash)
  Assert.StartsWith("sha256:", JobParameters.schemaHash)

// Orders.g.fs: the root schema is an array of objects.

let private parseOrders = JsonContract.parseString Orders.contract

[<Fact>]
let ``root array of objects parses into a list of generated records`` () =
  let json =
    """
    [
      { "id": -10, "status": "open", "code": "B22", "customer": { "name": "Ann" },
        "lineGroups": [ [ { "sku": "X", "discount": -0.5 }, { "sku": "Y", "discount": null } ], [] ] },
      { "id": 2, "status": null, "customer": { "name": "Bob" } }
    ]
    """

  let expected: Orders = [
    {
      Id = -10
      Status = Some "open"
      Code = Some "B22"
      Customer = { Name = "Ann" }
      LineGroups =
        Some [
          [ { Sku = "X"; Discount = Some -0.5M }; { Sku = "Y"; Discount = None } ]
          []
        ]
    }
    {
      Id = 2
      Status = None
      Code = None
      Customer = { Name = "Bob" }
      LineGroups = None
    }
  ]

  match parseOrders json with
  | Ok orders -> Assert.Equal<Orders>(expected, orders)
  | Error errors -> failwith $"Expected parsed orders but got %A{errors}."

[<Fact>]
let ``root array of objects reports item errors with JSON paths`` () =
  let json =
    """
    [
      { "id": -11, "status": "pending", "code": "C333", "customer": { "name": "" }, "extra": 1,
        "lineGroups": [ [ { "sku": "X", "discount": 1 } ] ] },
      { "id": 1.5, "customer": { "name": "Bob" } }
    ]
    """

  match parseOrders json with
  | Ok orders -> failwith $"Expected validation errors but got %A{orders}."
  | Error errors ->
    let errors = errors |> List.map (fun error -> error.Path, error.Code)

    let expected = [
      "$[0].id", JsonContractErrorCode.Minimum
      "$[0].status", JsonContractErrorCode.EnumValue
      // enum is checked together with maxLength and pattern: "C333" is in enum but too long.
      "$[0].code", JsonContractErrorCode.MaxLength
      "$[0].customer.name", JsonContractErrorCode.MinLength
      "$[0].lineGroups[0][0].discount", JsonContractErrorCode.Maximum
      "$[0].extra", JsonContractErrorCode.UnknownProperty
      "$[1].id", JsonContractErrorCode.ExpectedInteger
      "$[1].status", JsonContractErrorCode.Required
    ]

    Assert.Equal<(string * JsonContractErrorCode) list>(List.sort expected, List.sort errors)

[<Fact>]
let ``root array constraints and root kind are checked`` () =
  match parseOrders "[]", parseOrders "{}" with
  | Error [ minItems ], Error [ expectedArray ] ->
    Assert.Equal(("$", JsonContractErrorCode.MinItems), (minItems.Path, minItems.Code))
    Assert.Equal(("$", JsonContractErrorCode.ExpectedArray), (expectedArray.Path, expectedArray.Code))
    Assert.Equal("Root value must be an array.", expectedArray.Message)
  | other -> failwith $"Expected one error for each document but got %A{other}."
