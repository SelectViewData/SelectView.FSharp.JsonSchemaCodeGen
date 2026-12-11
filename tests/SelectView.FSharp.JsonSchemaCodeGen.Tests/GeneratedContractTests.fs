/// Tests for the files in Contracts/*.g.fs, which the MSBuild targets regenerate
/// from Contracts/*.schema.json on every build of this project.
module SelectView.FSharp.JsonSchemaCodeGen.Tests.GeneratedContractTests

open System
open System.ComponentModel
open System.IO
open System.Reflection
open System.Text.Json
open System.Text.Json.Schema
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
[<InlineData("catalog-item.schema.json", "CatalogItem.g.fs", "CatalogItem")>]
[<InlineData("marker.schema.json", "Marker.g.fs", "Marker")>]
[<InlineData("nullable-root.schema.json", "NullableRoot.g.fs", "NullableRoot")>]
[<InlineData("scalar-string.schema.json", "ScalarString.g.fs", "ScalarString")>]
[<InlineData("scalar-integer.schema.json", "ScalarInteger.g.fs", "ScalarInteger")>]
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

// CatalogItem.g.fs: description, empty objects, defaults and formats.

let private parseCatalog = JsonContract.parseString CatalogItem.contract

let private catalogErrors json =
  match parseCatalog json with
  | Ok value -> failwith $"Expected validation errors but got %A{value}."
  | Error errors -> errors |> List.map (fun error -> error.Path, error.Code) |> List.sort

let private catalogValue json =
  match parseCatalog json with
  | Ok value -> value
  | Error errors -> failwith $"Expected a parsed catalog item but got %A{errors}."

let private catalogWith (properties: string) =
  """{"id":"123e4567-e89b-12d3-a456-426614174000","createdAt":"2024-02-29T13:45:30.5+02:00","marker":{}"""
  + properties
  + "}"

[<Fact>]
let ``missing optional properties take their schema defaults`` () =
  Assert.Equal(
    {
      CreatedAt = DateTimeOffset(2024, 2, 29, 13, 45, 30, 500, TimeSpan.FromHours 2.0)
      Enabled = true
      Flags = None
      Homepage = None
      Id = Guid "123e4567-e89b-12d3-a456-426614174000"
      Label = Some "abc"
      LegacyId = None
      Limit = 50
      Marker = CatalogItemMarker()
      Offset = -1
      OpensAt = TimeOnly(9, 30)
      Ratio = 0.25M
      ReleaseDate = DateOnly(2024, 2, 29)
      Settings = {
        Marker = CatalogItemSettingsMarker()
        Mode = "compact"
        Note = None
        Size = 3
      }
      Tags = [ "a"; "b" ]
    },
    catalogValue (catalogWith "")
  )

[<Fact>]
let ``present values replace the defaults`` () =
  let value =
    catalogValue (
      catalogWith
        ""","legacyId":"00000000-0000-0000-0000-00000000000a","releaseDate":"2025-01-31","opensAt":"17:00:00.125z",
           "homepage":"https://example.com/x","limit":500,"offset":0,"ratio":1,"enabled":false,"label":"x",
           "tags":[],"flags":[{},{}],"settings":{"size":1,"mode":"full","note":"n","marker":{}}"""
    )

  Assert.Equal(Some(Guid "00000000-0000-0000-0000-00000000000a"), value.LegacyId)
  Assert.Equal(DateOnly(2025, 1, 31), value.ReleaseDate)
  Assert.Equal(TimeOnly(17, 0, 0, 125), value.OpensAt)
  Assert.Equal(Some(Uri "https://example.com/x"), value.Homepage)
  Assert.Equal((500, 0, 1M, false), (value.Limit, value.Offset, value.Ratio, value.Enabled))
  Assert.Equal(Some "x", value.Label)
  Assert.Equal<string list>([], value.Tags)
  Assert.Equal(Some [ CatalogItemFlagsItem(); CatalogItemFlagsItem() ], value.Flags)

  Assert.Equal(
    {
      Marker = CatalogItemSettingsMarker()
      Mode = "full"
      Note = Some "n"
      Size = 1
    },
    value.Settings
  )

[<Fact>]
let ``explicit null is an error for a non-nullable default and None for a nullable one`` () =
  Assert.Equal<(string * JsonContractErrorCode) list>(
    [ "$.limit", JsonContractErrorCode.ExpectedInteger ],
    catalogErrors (catalogWith ""","limit":null""")
  )

  let value = catalogValue (catalogWith ""","label":null,"homepage":null""")
  Assert.Equal(None, value.Label)
  Assert.Equal(None, value.Homepage)

[<Fact>]
let ``formats and the string keywords next to them are enforced`` () =
  let errors =
    catalogErrors
      """{"id":"123e4567e89b12d3a456426614174000","createdAt":"2024-02-29T13:45:30","marker":{},
          "legacyId":"123E4567-E89B-12D3-A456-426614174000","releaseDate":"2023-02-29","opensAt":"09:30:00+02:00",
          "homepage":"/tmp/report.txt"}"""

  Assert.Equal<(string * JsonContractErrorCode) list>(
    List.sort [
      "$.id", JsonContractErrorCode.InvalidFormat
      "$.createdAt", JsonContractErrorCode.InvalidFormat
      "$.legacyId", JsonContractErrorCode.Pattern
      "$.releaseDate", JsonContractErrorCode.InvalidFormat
      "$.opensAt", JsonContractErrorCode.InvalidFormat
      "$.homepage", JsonContractErrorCode.InvalidFormat
    ],
    errors
  )

  Assert.Equal<(string * JsonContractErrorCode) list>(
    [ "$.homepage", JsonContractErrorCode.MaxLength ],
    catalogErrors (catalogWith ""","homepage":"https://example.com/a-very-long-path-that-is-too-long" """)
  )

[<Fact>]
let ``empty objects reject properties and other kinds`` () =
  Assert.Equal<(string * JsonContractErrorCode) list>(
    List.sort [
      "$.marker.x", JsonContractErrorCode.UnknownProperty
      "$.flags[1]", JsonContractErrorCode.ExpectedObject
      "$.settings.marker.y", JsonContractErrorCode.UnknownProperty
    ],
    catalogErrors
      """{"id":"123e4567-e89b-12d3-a456-426614174000","createdAt":"2024-02-29T13:45:30Z","marker":{"x":1},
          "flags":[{},[]],"settings":{"size":1,"marker":{"y":null}}}"""
  )

  Assert.Equal<(string * JsonContractErrorCode) list>(
    [ "$.marker", JsonContractErrorCode.Required ],
    catalogErrors """{"id":"123e4567-e89b-12d3-a456-426614174000","createdAt":"2024-02-29T13:45:30Z"}"""
  )

[<Fact>]
let ``empty root object contract accepts only {}`` () =
  let parseMarker = JsonContract.parseString Marker.contract

  Assert.Equal(Ok(Marker()), parseMarker "{}")

  match parseMarker """{"a":1}""", parseMarker "[]" with
  | Error [ unknown ], Error [ expectedObject ] ->
    Assert.Equal(("$.a", JsonContractErrorCode.UnknownProperty), (unknown.Path, unknown.Code))
    Assert.Equal(("$", JsonContractErrorCode.ExpectedObject), (expectedObject.Path, expectedObject.Code))
  | other -> failwith $"Expected one error for each document but got %A{other}."

[<Fact>]
let ``empty object types have structural equality`` () =
  Assert.True(Marker() = Marker())
  Assert.True(CatalogItemMarker() = CatalogItemMarker())
  Assert.Equal(Marker().GetHashCode(), Marker().GetHashCode())
  Assert.True((Marker(), 1) = (Marker(), 1))
  Assert.True([ CatalogItemFlagsItem() ] = [ CatalogItemFlagsItem() ])
  Assert.True(Some(CatalogItemMarker()) = Some(CatalogItemMarker()))
  Assert.False(box (Marker()) = box (CatalogItemMarker()))
  Assert.Equal(catalogValue (catalogWith ""), catalogValue (catalogWith ""","marker":{ }"""))

[<Fact>]
let ``empty object types serialize with System.Text.Json as {}`` () =
  Assert.Equal("{}", JsonSerializer.Serialize(Marker()))
  Assert.Equal("{}", JsonSerializer.Serialize(CatalogItemMarker()))
  Assert.Equal(Marker(), Assert.IsType<Marker>(JsonSerializer.Deserialize("{}", typeof<Marker>)))

  let settings = JsonSerializer.Serialize((catalogValue (catalogWith "")).Settings)
  Assert.Equal("""{"Marker":{},"Mode":"compact","Note":null,"Size":3}""", settings)

[<Fact>]
let ``empty object types export an object JSON schema with no properties`` () =
  // Microsoft.AspNetCore.OpenApi builds its schemas with this exporter.
  let schema = JsonSchemaExporter.GetJsonSchemaAsNode(JsonSerializerOptions.Default, typeof<Marker>)
  Assert.Equal("""{"type":"object"}""", schema.ToJsonString())

[<Fact>]
let ``formatted fields serialize back to strings that the contract accepts`` () =
  let value = catalogValue (catalogWith ""","homepage":"https://example.com/x" """)
  let json = JsonSerializer.Serialize {| id = value.Id; createdAt = value.CreatedAt; releaseDate = value.ReleaseDate; homepage = value.Homepage |}

  Assert.Equal(
    """{"createdAt":"2024-02-29T13:45:30.5+02:00","homepage":"https://example.com/x","id":"123e4567-e89b-12d3-a456-426614174000","releaseDate":"2024-02-29"}""",
    json
  )

[<Fact>]
let ``description becomes System.ComponentModel.Description on types and properties`` () =
  let description (provider: ICustomAttributeProvider) =
    provider.GetCustomAttributes(typeof<DescriptionAttribute>, false)
    |> Array.map (fun attribute -> (attribute :?> DescriptionAttribute).Description)

  Assert.Equal<string array>([| "An item in the \"catalog\"." |], description typeof<CatalogItem>)
  Assert.Equal<string array>([| "Item id." |], description (nonNull (typeof<CatalogItem>.GetProperty "Id")))
  Assert.Equal<string array>([| "Display settings." |], description typeof<CatalogItemSettings>)
  Assert.Equal<string array>([| "Marks the item." |], description typeof<CatalogItemMarker>)
  Assert.Equal<string array>([| "A message with no payload." |], description typeof<Marker>)
  Assert.Empty(description (nonNull (typeof<CatalogItem>.GetProperty "Limit")))

[<Fact>]
let ``schema hash of the checked-in contract ignores annotations and formatting`` () =
  let schema = File.ReadAllText(Path.Combine(AppContext.BaseDirectory, "Contracts", "catalog-item.schema.json"))

  let options = {
    Namespace = "Other"
    TypeName = "CatalogItem"
    ModuleName = "CatalogItem"
  }

  let reformatted =
    schema
      .Replace("\"description\": \"Item id.\", ", "")
      .Replace("\"title\": \"Catalog item\",", "\"title\": \"Renamed\",")
      .Replace("\"required\": [\"id\", \"createdAt\", \"marker\"]", "\"required\": [\"marker\", \"id\", \"createdAt\"]")
      .Replace("\"default\": 50", "\"default\": 5e1")
      .Replace("\"enum\": [\"compact\", \"full\"]", "\"enum\": [\"full\", \"compact\"]")

  Assert.NotEqual<string>(schema, reformatted)

  match JsonSchemaCodeGen.generate options reformatted with
  | Ok source -> Assert.Contains($"let schemaHash = \"{CatalogItem.schemaHash}\"", source)
  | Error error -> failwith (GeneratorError.message error)
