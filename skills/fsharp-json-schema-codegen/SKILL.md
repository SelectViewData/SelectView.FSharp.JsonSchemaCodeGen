---
name: fsharp-json-schema-codegen
description: Use when an F# project turns a checked-in JSON Schema file into F# records and a validating parser with SelectView.FSharp.JsonSchemaCodeGen - adding a JsonSchemaContract item, changing a *.schema.json file, fixing a JSONSCHEMA build error (unsupported keyword, keyword on the wrong type, inconsistent bounds, identifier collision), parsing JSON with JsonContract.parseString, reading JsonContractError results, or writing a JsonObject.parse parser by hand.
---

# F# contracts from JSON Schema

`SelectView.FSharp.JsonSchemaCodeGen` generates an F# file from a JSON
Schema file before each compile. The generated file has one record per
object, a `JsonObject.parse` parser per record, a `schemaHash` and a
`contract` value. The JSON Schema file is the source of truth. Requirements:
.NET 11 SDK.

## Set up

```sh
dotnet add package SelectView.FSharp.JsonSchemaCodeGen
```

```xml
<ItemGroup>
  <JsonSchemaContract Include="Contracts/sync-job.schema.json"
                      OutputPath="Contracts/SyncJob.g.fs"
                      Namespace="MyApp.Contracts"
                      TypeName="SyncJobParameters" />
  <Compile Include="Contracts/SyncJob.g.fs" />
  <Compile Include="Program.fs" />
</ItemGroup>
```

```fsharp
open SelectView.FSharp.JsonSchemaCodeGen.JsonContracts
open MyApp.Contracts

match JsonContract.parseString SyncJobParameters.contract json with
| Ok parameters -> run parameters
| Error errors -> for e in errors do printfn $"{e.Path}: {e.Message}"
```

`parseString` never throws on bad input: text that is not JSON gives one
`MalformedJson` error at `$`. Use `JsonContract.parse contract element` when
you already hold a `JsonElement`.

## Rules

1. Edit the schema, never the `.g.fs` file. The build overwrites it.
2. Commit the `.g.fs` file next to the schema. List it as a `<Compile>` item
   yourself, before the files that use it (F# compile order).
3. Every object needs `"additionalProperties": false` and at least one
   property, and every name in `required` must be in `properties`. Every
   value needs `type`. Arrays need `items`.
4. Keywords are accepted only on the type they apply to; anything else fails
   the build with `error JSONSCHEMA` instead of being ignored:
   - all types: `$schema`, `title`, `description`, `type`
   - object: `properties`, `required`, `additionalProperties`
   - string: `enum`, `minLength`, `maxLength`, `pattern` (all checked together)
   - integer, number: `minimum`, `maximum`
   - array: `items`, `minItems`, `maxItems`

   Any other keyword (`$ref`, `oneOf`, `anyOf`, `allOf`, `const`, `format`,
   `default`, `if`, `uniqueItems`, `exclusiveMinimum`, ...) fails too. Do not
   work around it by removing the check; change the schema.
5. The build also rejects: empty `enum`, non-string `enum` values,
   integer bounds that are not whole numbers in the `int` range, negative
   `minLength`/`maxLength`/`minItems`/`maxItems`, `minimum` > `maximum` (and
   the same for lengths and item counts), and a `pattern` that is not a valid
   .NET regex.
6. Missing is not null. Optional means "not in `required`"; nullable means
   `"type": ["string", "null"]` (only one non-null type). An optional
   property that is not nullable rejects an explicit `null`
   (`ExpectedString`, `ExpectedInteger`, ...). A nullable string with `enum`
   must list `null` in `enum` too: `"enum": ["a", null]`.
7. Property names become PascalCase fields and camelCase bindings (`-`, `_`
   and spaces split words). Names that become F# keywords (`type`, `in`,
   ...), start with a digit, or collide with another property fail the build.
   Nested records are named `<Parent><Property>`; array item objects
   `<Parent><Property>Item`. A root array of objects gives
   `type <TypeName> = <TypeName>Item list`; a nullable root object gives
   `<TypeName>Value`.
8. To check that the committed file matches the schema, compare it with
   `JsonSchemaCodeGen.generate` in a test, or run
   `git diff --exit-code -- '*.g.fs'` after a CI build.
9. The build regenerates a file only when its schema, the project file, the
   package targets or the generator changed. Delete the `.g.fs` file to
   force regeneration.

## Type mapping

| Schema | F# |
| --- | --- |
| `string`, string `enum` | `string` |
| `integer` | `int` |
| `number` | `decimal` |
| `boolean` | `bool` |
| `array` | `'T list` |
| `object` | nested record |
| not in `required`, or nullable | `'T option` (never `'T option option`) |

| Property | Field parser | missing | `null` |
| --- | --- | --- | --- |
| required, not nullable | `Field.required` | `Required` | `Expected...` |
| required, nullable | `Field.required` + `Json.nullable` | `Required` | `None` |
| optional, not nullable | `Field.optional` | `None` | `Expected...` |
| optional, nullable | `Field.optionalNullable` | `None` | `None` |

`Field.optionalWithDefault name value parser` gives `value` only when the
property is missing; an explicit `null` goes to the parser.

## Errors

`JsonContract.parseString` and `JsonContract.parse` return all errors at
once, as `JsonContractError` records with `Path` (`$`, `$.settings.batchSize`,
`$.targets[0].id`, `$[0].id`), `Code` and `Message`. Codes:
`MalformedJson` (text is not JSON), `ExpectedObject`, `ExpectedString`,
`ExpectedInteger`, `ExpectedNumber`, `ExpectedBoolean`, `ExpectedArray`
(wrong kind, or `null` where not nullable), `Required`, `UnknownProperty`,
`Minimum`, `Maximum`, `MinLength`, `MaxLength` (Unicode code points),
`MinItems`, `MaxItems`, `Pattern`, `EnumValue`. Errors on the root value say
`Root value ...`. Constraints on one field stop at the first failure; errors
across fields and array items are collected.
