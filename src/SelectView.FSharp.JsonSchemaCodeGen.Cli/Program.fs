module SelectView.FSharp.JsonSchemaCodeGen.Cli.Program

open System
open System.Collections.Generic
open System.IO
open SelectView.FSharp.JsonSchemaCodeGen

type private CliOptions = {
  SchemaPath: string
  OutputPath: string
  Namespace: string
  TypeName: string
  ModuleName: string
}

module private CliOptions =
  let private next (args: string array) (index: byref<int>) option =
    index <- index + 1

    if index >= args.Length then
      failwith $"Missing value for {option}."

    args[index]

  let private tryGet (values: IReadOnlyDictionary<string, string>) key =
    match values.TryGetValue(key) with
    | true, value when not (String.IsNullOrWhiteSpace value) -> Some value
    | _ -> None

  let private required values key =
    tryGet values key
    |> Option.defaultWith (fun () -> failwith $"Missing required --{key} argument.")

  let parse (args: string array) =
    let values = Dictionary<string, string>(StringComparer.Ordinal)
    let mutable index = 0

    while index < args.Length do
      let arg = args[index]

      if not (arg.StartsWith("--", StringComparison.Ordinal)) then
        failwith $"Unexpected argument '{arg}'."

      values[arg[2..]] <- next args &index arg
      index <- index + 1

    let typeName = required values "type-name"

    {
      SchemaPath = required values "schema"
      OutputPath = required values "output"
      Namespace = required values "namespace"
      TypeName = typeName
      ModuleName = tryGet values "module-name" |> Option.defaultValue typeName
    }

let private writeIfChanged (path: string) content =
  let outputDirectory = Path.GetDirectoryName path

  match outputDirectory with
  | Null -> ()
  | NonNull outputDirectory when not (String.IsNullOrWhiteSpace outputDirectory) ->
    Directory.CreateDirectory outputDirectory |> ignore
  | NonNull _ -> ()

  if File.Exists path && File.ReadAllText path = content then
    ()
  else
    File.WriteAllText(path, content)

// "origin: error CODE: message" is the MSBuild canonical format, so Exec reports it as a build error.
let private fail (origin: string) (message: string) =
  Console.Error.WriteLine $"{origin}: error JSONSCHEMA: {message}"
  1

let private usage =
  "Usage: --schema <file.json> --output <file.fs> --namespace <Namespace> --type-name <TypeName> [--module-name <ModuleName>]"

[<EntryPoint>]
let main args =
  match (try Ok(CliOptions.parse args) with ex -> Error ex.Message) with
  | Error message -> fail "SelectView.FSharp.JsonSchemaCodeGen" $"{message} {usage}"
  | Ok options ->
    try
      let generatorOptions: GeneratorOptions = {
        Namespace = options.Namespace
        TypeName = options.TypeName
        ModuleName = options.ModuleName
      }

      match JsonSchemaCodeGen.generate generatorOptions (File.ReadAllText options.SchemaPath) with
      | Ok source ->
        writeIfChanged options.OutputPath source
        0
      | Error error -> fail options.SchemaPath (GeneratorError.message error)
    with ex ->
      fail options.SchemaPath ex.Message
