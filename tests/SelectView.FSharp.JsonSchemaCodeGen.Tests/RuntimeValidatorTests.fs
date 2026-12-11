/// Tests for JsonSchemaCodeGen.compileValidator and computeSchemaHash: the run-time validator must agree
/// with the generated parsers in Contracts/*.g.fs on every input.
module SelectView.FSharp.JsonSchemaCodeGen.Tests.RuntimeValidatorTests

open System
open System.IO
open SelectView.FSharp.JsonSchemaCodeGen
open SelectView.FSharp.JsonSchemaCodeGen.JsonContracts
open SelectView.FSharp.JsonSchemaCodeGen.Tests.Contracts
open Xunit

let private compile schemaJson =
  match JsonSchemaCodeGen.compileValidator schemaJson with
  | Ok contract -> contract
  | Error error -> failwith (GeneratorError.message error)

/// The validator compiled from contract.SchemaJson gives the same result, errors and their order included.
let private agrees (contract: JsonContract<'T>) (inputs: string list) =
  let validator = compile contract.SchemaJson

  inputs
  |> List.map (fun json ->
    let expected = JsonContract.parseString contract json |> Result.map ignore
    Assert.Equal((json, expected), (json, JsonContract.parseString validator json))
    expected)

let private assertAgrees (contract: JsonContract<'T>) (inputs: string list) =
  let results = agrees contract inputs

  // Guard against a vacuous comparison: the inputs cover both outcomes and multi-error lists.
  Assert.Contains(results, Result.isOk)
  Assert.Contains(results, (function Error(_ :: _ :: _) -> true | _ -> false))

let private jobWith (properties: string) =
  """{"companyId":"A","mode":"full","notifyEmail":null,"settings":{"batch-size":1}""" + properties + "}"

[<Fact>]
let ``validator agrees with the generated JobParameters parser`` () =
  assertAgrees JobParameters.contract [
    jobWith ""
    jobWith
      ""","limit":100,"threshold":0.75,"dryRun":true,"tags":["😀"],"targets":[{"id":1,"label":"x"},{"id":2.0}]"""
    ""
    "{"
    "{} {}"
    "{}"
    "[]"
    "42"
    "null"
    """{"mode":"full","notifyEmail":null,"settings":{"batch-size":1}}"""
    jobWith ""","zeta":1,"alpha":2"""
    """{"zeta":1,"companyId":"","mode":"other","notifyEmail":5,"settings":{"batch-size":0,"notify_email":3,"x":1}}"""
    """{"companyId":"ABCDEFGHIJKLMNOPQRSTU","mode":null,"notifyEmail":"a","settings":{}}"""
    """{"companyId":"abc","mode":"incremental","notifyEmail":"a","settings":null}"""
    """{"companyId":"Ä","mode":"full","settings":{"batch-size":"1"}}"""
    jobWith ""","limit":2147483648"""
    jobWith ""","limit":-2147483649"""
    jobWith ""","limit":1.0"""
    jobWith ""","limit":1e2"""
    jobWith ""","limit":1.5"""
    jobWith ""","limit":0"""
    jobWith ""","limit":501"""
    jobWith ""","limit":"5" """
    jobWith ""","limit":null"""
    jobWith ""","threshold":null"""
    jobWith ""","threshold":1.5"""
    jobWith ""","threshold":1.6,"dryRun":"true" """
    jobWith ""","threshold":-0.1,"dryRun":1"""
    jobWith ""","threshold":1e400"""
    jobWith ""","threshold":"0.5" """
    jobWith ""","tags":["a","b","c","d","e","f"]"""
    jobWith ""","tags":["",1,null]"""
    jobWith ""","tags":"a" """
    jobWith ""","tags":null"""
    jobWith ""","targets":[]"""
    jobWith ""","targets":[{}]"""
    jobWith ""","targets":[{"id":1.5,"x":1},{"id":2,"label":null},3]"""
  ]

[<Fact>]
let ``validator agrees with the generated Orders parser`` () =
  let orders (properties: string) =
    """[{"id":1,"status":"open","customer":{"name":"Ann"}""" + properties + "}]"

  assertAgrees Orders.contract [
    orders ""
    orders ""","code":"A1","lineGroups":[[{"sku":"a","discount":-0.5}],[],[{"sku":"b","discount":null}]]"""
    """[{"id":1.0,"status":null,"customer":{"name":"😀"}}]"""
    "[]"
    "{}"
    "[{}]"
    "[null, 1]"
    """[{"id":-11,"status":"pending","customer":{"name":""},"extra":true}]"""
    """[{"id":1000001,"customer":{}},{"id":"1","status":"open","customer":null}]"""
    orders ""","code":"D4" """
    orders ""","code":"😀😀" """
    orders ""","code":"B2222" """
    orders ""","code":"a1" """
    orders ""","code":null"""
    orders ""","lineGroups":[[{"discount":-0.6,"x":1}],[{"sku":1,"discount":0.1}]]"""
    orders ""","lineGroups":[{"sku":"a"}]"""
  ]

[<Fact>]
let ``validator agrees with the generated CatalogItem parser`` () =
  let catalogWith (properties: string) =
    """{"id":"123e4567-e89b-12d3-a456-426614174000","createdAt":"2024-02-29T13:45:30.5+02:00","marker":{}"""
    + properties
    + "}"

  assertAgrees CatalogItem.contract [
    catalogWith ""
    catalogWith
      ""","legacyId":"00000000-0000-0000-0000-00000000000a","releaseDate":"2025-01-31","opensAt":"17:00:00.125z",
          "homepage":"https://example.com/x","limit":500,"offset":-2147483648,"ratio":-1e-3,"enabled":false,
          "label":null,"tags":[],"flags":[{},{}],"settings":{"size":1,"mode":"full","note":"n","marker":{}}"""
    "{}"
    """{"id":"x","createdAt":"2024-02-29T13:45:30","marker":null}"""
    """{"id":"{123e4567-e89b-12d3-a456-426614174000}","createdAt":"2024-02-30T00:00:00Z","marker":[]}"""
    catalogWith ""","legacyId":"123E4567-E89B-12D3-A456-426614174000" """
    catalogWith ""","legacyId":"not-a-uuid" """
    catalogWith ""","releaseDate":"2023-02-29","opensAt":"09:30:00+02:00" """
    catalogWith ""","releaseDate":"2024-1-1","opensAt":"24:00:00Z" """
    catalogWith ""","releaseDate":null,"opensAt":null"""
    catalogWith ""","homepage":null"""
    catalogWith ""","homepage":"C:/x" """
    catalogWith ""","homepage":"not a uri" """
    catalogWith ""","homepage":"https://example.com/aaaaaaaaaaaaaaaaaaaaaaaaaaaa" """
    catalogWith ""","limit":0,"offset":-2147483649,"ratio":"x","enabled":null"""
    catalogWith ""","limit":"5","offset":1.5,"ratio":null,"enabled":"yes" """
    catalogWith ""","label":5,"tags":[1,null],"flags":[{"x":1},null]"""
    catalogWith ""","marker":{"a":1,"b":2}"""
    catalogWith ""","settings":{}"""
    catalogWith ""","settings":null"""
    catalogWith ""","settings":{"size":0,"mode":"x","note":null,"marker":{"y":1},"z":1}"""
    catalogWith ""","settings":{"size":3,"mode":null,"marker":null}"""
  ]

[<Fact>]
let ``validator agrees with the generated Marker parser and JsonContract.emptyObject`` () =
  let inputs = [ "{}"; """{"b":1,"a":2}"""; "[]"; "null"; "{"; """{"a":{}}""" ]

  assertAgrees Marker.contract inputs
  assertAgrees JsonContract.emptyObject inputs

[<Fact>]
let ``validator agrees with generated parsers for nullable and scalar roots`` () =
  assertAgrees NullableRoot.contract [
    "null"
    """{"code":"1\\a"}"""
    """{"code":"12\\b","meta":null,"items":null}"""
    """{"code":"1\\a","meta":{"note":"ab"},"items":[1,2]}"""
    """{"code":"1a","meta":{"note":"abc","x":1},"items":[1,2,3]}"""
    """{"meta":[],"items":{}}"""
    """{"code":"1\\a","items":[null,"x"]}"""
    "[]"
    "1"
  ]

  // Scalar roots report at most one error, so only the outcomes are compared.
  let scalar contract inputs =
    let results = agrees contract inputs
    Assert.Contains(results, Result.isOk)
    Assert.Contains(results, Result.isError)

  scalar ScalarString.contract [ "\"ab\""; "\"a\""; "\"A\""; "\"1\""; "null"; "1"; "{}"; "\"\\uD800\"" ]
  scalar ScalarInteger.contract [ "0"; "10"; "-1"; "11"; "1.5"; "\"1\""; "null"; "[1]" ]

[<Fact>]
let ``a lone surrogate in the payload gives MalformedJson instead of throwing`` () =
  let isMalformed =
    function
    | Error [ { Path = "$"; Code = JsonContractErrorCode.MalformedJson } ] -> true
    | _ -> false

  let payloads = [
    """{"companyId":"\uD800","mode":"full","notifyEmail":null,"settings":{"batch-size":1}}"""
    jobWith ""","\uD800":1"""
    jobWith ""","tags":["\uDC00"]"""
  ]

  let validator = compile JobParameters.contract.SchemaJson

  for payload in payloads do
    let generated = JsonContract.parseString JobParameters.contract payload
    Assert.True(isMalformed generated, $"%A{generated}")
    Assert.Equal(generated |> Result.map ignore, JsonContract.parseString validator payload)

    use document = System.Text.Json.JsonDocument.Parse payload
    Assert.True(isMalformed (JsonContract.parse validator document.RootElement))

[<Fact>]
let ``a pattern that times out is a pattern error, not an exception`` () =
  let validator =
    compile """{"type":"object","additionalProperties":false,"required":["s"],"properties":{"s":{"type":"string","pattern":"^(a+)+$"}}}"""

  let payload = "{\"s\":\"" + String('a', 40) + "!\"}"

  Assert.Equal(
    Error [ { Path = "$.s"; Code = JsonContractErrorCode.Pattern; Message = "s has an invalid format." } ],
    JsonContract.parseString validator payload
  )

[<Fact>]
let ``schemaJson round-trips line endings and escapes through generate and compileValidator`` () =
  let schema =
    "{\r\n\t\"description\": \"Zażółć 😀 \u2028 \u0085 tab\\t back\\\\slash \\\"q\\\"\",\r\t\"type\": \"string\",\n\t\"pattern\": \"^\\\\d+$\"\r\n}\r\n"

  let expected = schema.Replace("\r\n", "\n").Replace("\r", "\n")

  let options = {
    Namespace = "Sample"
    TypeName = "Sample"
    ModuleName = "Sample"
  }

  let source =
    match JsonSchemaCodeGen.generate options schema with
    | Ok source -> source
    | Error error -> failwith (GeneratorError.message error)

  // The emitted literal uses JSON string escapes only, all of which F# reads the same way.
  let literal =
    Text.RegularExpressions.Regex.Match(source, "let schemaJson = (\".*\")\n").Groups[1].Value

  Assert.DoesNotContain("\r", source)
  Assert.Equal(expected, Text.Json.JsonSerializer.Deserialize<string> literal)
  Assert.Equal(expected, (compile schema).SchemaJson)
  Assert.Equal(JsonSchemaCodeGen.computeSchemaHash expected, JsonSchemaCodeGen.computeSchemaHash schema)

[<Fact>]
let ``generated contracts carry their schema text and its hash`` () =
  let file name = File.ReadAllText(Path.Combine(AppContext.BaseDirectory, "Contracts", name))

  let check (schemaFile: string) (contract: JsonContract<'T>) =
    // generate normalizes line endings to LF, so a CRLF checkout still matches.
    Assert.Equal((file schemaFile).Replace("\r\n", "\n"), contract.SchemaJson)
    Assert.Equal(Ok contract.SchemaHash, JsonSchemaCodeGen.computeSchemaHash contract.SchemaJson)

    let validator = compile contract.SchemaJson
    Assert.Equal(contract.SchemaHash, validator.SchemaHash)
    Assert.Equal(contract.SchemaJson, validator.SchemaJson)

  check "job-parameters.schema.json" JobParameters.contract
  check "orders.schema.json" Orders.contract
  check "catalog-item.schema.json" CatalogItem.contract
  check "marker.schema.json" Marker.contract
  check "nullable-root.schema.json" NullableRoot.contract
  check "scalar-string.schema.json" ScalarString.contract
  check "scalar-integer.schema.json" ScalarInteger.contract

[<Fact>]
let ``JsonContract.emptyObject hash matches its schema`` () =
  Assert.Equal(Ok JsonContract.emptyObject.SchemaHash, JsonSchemaCodeGen.computeSchemaHash JsonContract.emptyObject.SchemaJson)
  Assert.Equal(Marker.schemaHash, JsonContract.emptyObject.SchemaHash)

[<Fact>]
let ``property names need not be F# identifiers`` () =
  let schema =
    """{"type":"object","additionalProperties":false,"required":["type"],"properties":{"type":{"type":"string"},"1st":{"type":"integer"}}}"""

  let validator = compile schema
  Assert.Equal(Ok(), JsonContract.parseString validator """{"type":"a","1st":1}""")

  Assert.Equal(
    Error [ { Path = "$.1st"; Code = JsonContractErrorCode.ExpectedInteger; Message = "1st must be an integer." } ],
    JsonContract.parseString validator """{"type":"a","1st":"x"}"""
  )

let private bothErrors schemaJson =
  match JsonSchemaCodeGen.compileValidator schemaJson, JsonSchemaCodeGen.computeSchemaHash schemaJson with
  | Error compileError, Error hashError ->
    Assert.Equal(compileError, hashError)
    compileError
  | other -> failwith $"Expected both to fail but got %A{other}."

[<Fact>]
let ``malformed schema JSON gives InvalidSchema`` () =
  match bothErrors "{ not json" with
  | InvalidSchema _ -> ()
  | other -> failwith $"Expected InvalidSchema but got %A{other}."

let private generateOptions = {
  Namespace = "Sample"
  TypeName = "Sample"
  ModuleName = "Sample"
}

[<Fact>]
let ``duplicate keys in the schema give InvalidSchema everywhere`` () =
  let schemas = [
    """{"type":"object","additionalProperties":false,"properties":{"o":{"type":"object","additionalProperties":false,
         "properties":{"size":{"type":"integer"}},"default":{"size":1,"size":2}}}}"""
    """{"type":"string","type":"integer"}"""
    """{"type":"object","additionalProperties":false,"default":{"a":1,"\u0061":2}}"""
  ]

  for schema in schemas do
    match bothErrors schema with
    | InvalidSchema _ as error -> Assert.Equal(Error error, JsonSchemaCodeGen.generate generateOptions schema)
    | other -> failwith $"Expected InvalidSchema but got %A{other}."

[<Fact>]
let ``a lone surrogate in the schema gives the same error everywhere`` () =
  let schemas = [
    """{"type":"string","description":"\uD800"}"""
    """{"type":"string","enum":["\uD800"]}"""
    """{"type":"object","additionalProperties":false,"properties":{"\uD800":{"type":"string"}}}"""
    """{"type":"string","pattern":"\uDC00"}"""
  ]

  for schema in schemas do
    match bothErrors schema with
    | UnsupportedSchemaShape("$", _) as error ->
      Assert.Equal(Error error, JsonSchemaCodeGen.generate generateOptions schema)
    | other -> failwith $"Expected UnsupportedSchemaShape at $ but got %A{other}."

[<Fact>]
let ``unsupported keyword gives UnsupportedKeyword`` () =
  Assert.Equal(
    UnsupportedKeyword "$ref",
    bothErrors """{"type":"object","additionalProperties":false,"properties":{"a":{"$ref":"#"}}}"""
  )

[<Fact>]
let ``unsupported shapes give UnsupportedSchemaShape like the generator`` () =
  let schemas = [
    """{"type":"object","properties":{"id":{"type":"integer"}}}"""
    """{"type":"array","items":{"type":"object","additionalProperties":false,"properties":{
         "inner":{"type":["object","null"],"additionalProperties":true}}}}"""
    """{"type":"object","additionalProperties":false,"properties":{"id":{"type":["string","integer"]}}}"""
    """{"type":"object","additionalProperties":false,"required":["id"],"properties":{"id":{"type":"integer","default":1}}}"""
  ]

  let options = {
    Namespace = "Sample"
    TypeName = "Sample"
    ModuleName = "Sample"
  }

  for schema in schemas do
    match bothErrors schema with
    | UnsupportedSchemaShape _ as error -> Assert.Equal(Error error, JsonSchemaCodeGen.generate options schema)
    | other -> failwith $"Expected UnsupportedSchemaShape but got %A{other}."
