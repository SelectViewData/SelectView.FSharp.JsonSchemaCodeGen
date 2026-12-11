---
name: fsharp-json-schema-codegen
description: Use when an F# project turns a checked-in JSON Schema file into F# records and a validating parser with SelectView.FSharp.JsonSchemaCodeGen - adding a JsonSchemaContract item, changing a *.schema.json file, using format, default or description in a schema, fixing a JSONSCHEMA build error (unsupported keyword or format, keyword on the wrong type, inconsistent bounds, invalid default, identifier collision), parsing JSON with JsonContract.parseString, validating against a schema known only at run time with JsonSchemaCodeGen.compileValidator, reading JsonContractError results, or writing a JsonObject.parse parser by hand.
---

# F# contracts from JSON Schema

`SelectView.FSharp.JsonSchemaCodeGen` generates an F# file from a JSON
Schema file before each compile. The generated file has one record per
object, a `JsonObject.parse` parser per record, a `schemaHash`, a
`schemaJson` (the schema text, line endings normalized to LF) and a `contract` value. The JSON Schema file is the source of truth. Requirements:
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
3. Every object needs `"additionalProperties": false`, and every name in
   `required` must be in `properties`. Every value needs `type`. Arrays need
   `items`. An object with no properties (`{}`) is allowed: it becomes a
   field-less struct (`[<Struct; CustomEquality; NoComparison>]`, all values
   equal, serializes as `{}`) parsed by `JsonObject.empty`, which reports any
   property as `UnknownProperty`.
4. Keywords are accepted only on the type they apply to; anything else fails
   the build with `error JSONSCHEMA` instead of being ignored:
   - all types: `$schema`, `title`, `description` (strings; annotations),
     `type`, `default` (optional object properties only, see rule 7)
   - object: `properties`, `required`, `additionalProperties`
   - string: `enum`, `minLength`, `maxLength`, `pattern`, `format` (all
     checked together, on the raw string, before the format conversion)
   - integer, number: `minimum`, `maximum`
   - array: `items`, `minItems`, `maxItems`

   Any other keyword (`$ref`, `oneOf`, `anyOf`, `allOf`, `const`, `if`,
   `uniqueItems`, `exclusiveMinimum`, ...) fails too. Do not work around it by
   removing the check; change the schema.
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
7. `default` is allowed only on an optional property (not in `required`),
   never on the root schema or on `items`. The value must pass the
   property's own schema (type, nullability, every constraint, `format`,
   nested objects); the build checks it with the runtime parsers. A
   non-nullable property with a default is not an option
   (`Limit: int`, `Field.optionalWithDefault "limit" 50 (...)`): missing gives
   the default, `null` gives `ExpectedInteger`. A nullable one stays an option
   (`default: null` gives `None`, `"abc"` gives `Some "abc"`); missing gives
   the default, `null` gives `None`.
8. A non-blank `description` on an object schema or a property becomes
   `[<System.ComponentModel.Description("...")>]` on the type or field. No
   `///` comments are generated.
9. `format` (string only) accepts exactly `uuid`, `date-time`, `date`,
   `time`, `uri`; any other value fails the build. See the table below.
10. `schemaHash` hashes the parsed schema's meaning: it ignores `$schema`,
   `title`, `description`, whitespace, key order, the order of `required`,
   `enum` and `type`, and number spelling (`1`, `1.0`, `1e0`); every change to
   types, nullability, `required`, constraints, `format`, property names or
   `default` changes it.
11. Property names become PascalCase fields and camelCase bindings (`-`, `_`
   and spaces split words). Names that become F# keywords (`type`, `in`,
   ...), start with a digit, or collide with another property fail the build.
   Nested records are named `<Parent><Property>`; array item objects
   `<Parent><Property>Item`. A root array of objects gives
   `type <TypeName> = <TypeName>Item list`; a nullable root object gives
   `<TypeName>Value`.
12. To check that the committed file matches the schema, compare it with
   `JsonSchemaCodeGen.generate` in a test, or run
   `git diff --exit-code -- '*.g.fs'` after a CI build.
13. For a schema known only at run time, `JsonSchemaCodeGen.compileValidator
   schemaJson` returns a `JsonContract<unit>` that gives the same result and
   the same errors as the generated parser; `computeSchemaHash` gives the
   generated `schemaHash`. Both reject the same schemas as `generate`,
   except F#-only problems: property names that are not F# identifiers or
   that collide as identifiers, and colliding nested type names. Use the
   same package version where code is generated and where it validates.
14. The build regenerates a file only when its schema, the project file, the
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
| `object` | nested record; no properties: field-less struct |
| not in `required` (without `default`), or nullable | `'T option` (never `'T option option`) |

| `format` | F# | Accepted strings |
| --- | --- | --- |
| `uuid` | `System.Guid` | `8-4-4-4-12` hex digits, any case, nothing else |
| `date-time` | `System.DateTimeOffset` | RFC 3339 `YYYY-MM-DDTHH:MM:SS[.frac](Z\|±HH:MM)`; `t`/`z` allowed; offset required, at most ±14:00; no leap second |
| `date` | `System.DateOnly` | RFC 3339 `YYYY-MM-DD`, a real calendar date, year ≥ 1 |
| `time` | `System.TimeOnly` | RFC 3339 full-time in UTC: `HH:MM:SS[.frac]` + `Z`, `+00:00` or `-00:00`; other offsets are rejected |
| `uri` | `System.Uri` | absolute RFC 3986 URI with a scheme; no relative refs, local paths or spaces |

Fractions beyond 7 digits are truncated to .NET ticks. A bad value gives
`InvalidFormat`. `System.Text.Json` writes `TimeOnly` without `Z`, so a .NET
producer of a `time` field must append `Z` itself.

| Property | Field parser | missing | `null` |
| --- | --- | --- | --- |
| required, not nullable | `Field.required` | `Required` | `Expected...` |
| required, nullable | `Field.required` + `Json.nullable` | `Required` | `None` |
| optional, not nullable | `Field.optional` | `None` | `Expected...` |
| optional, nullable | `Field.optionalNullable` | `None` | `None` |
| optional with `default`, not nullable | `Field.optionalWithDefault` | default | `Expected...` |
| optional with `default`, nullable | `Field.optionalWithDefault` + `Json.nullable` | default | `None` |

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
`MinItems`, `MaxItems`, `Pattern`, `EnumValue`, `InvalidFormat` (string
does not match its `format`). Errors on the root value say
`Root value ...`. Constraints on one field stop at the first failure; errors
across fields and array items are collected.
