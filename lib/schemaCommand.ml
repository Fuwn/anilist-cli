open Lwt.Infix

type t = FullSchema | Type of string | Directive of string

let operationNameQueryTextAndVariables = function
  | FullSchema -> ("IntrospectionQuery", SchemaQueries.fullSchemaQueryText, None)
  | Type typeName ->
      ( "IntrospectionTypeQuery",
        SchemaQueries.typeQueryText,
        Some (`Assoc [ ("name", `String typeName) ]) )
  | Directive _ ->
      ("IntrospectionDirectiveQuery", SchemaQueries.directiveQueryText, None)

let usageText =
  {|Usage: anilist schema [--type TYPE | --directive NAME]

  anilist schema
  anilist schema --type Media
  anilist schema --directive include|}

let usageError message =
  Error (message ^ "\nTry 'anilist schema --help' for examples.")

let missingValueError optionName =
  usageError ("Schema --" ^ optionName ^ " requires a value.")

let setOption optionName value current =
  if String.starts_with ~prefix:"--" value then missingValueError optionName
  else
    match current with
    | None -> Ok (Some value)
    | Some _ ->
        Error
          (Printf.sprintf "Schema command accepts at most one --%s option."
             optionName)

let ( let* ) = Result.bind

let rec parseArguments typeName directiveName = function
  | [] -> (
      match (typeName, directiveName) with
      | None, None -> Ok (`Command FullSchema)
      | Some _, Some _ ->
          usageError "Schema command accepts only one of --type or --directive."
      | Some "", None ->
          usageError "Schema --type requires a non-empty type name."
      | None, Some "" ->
          usageError "Schema --directive requires a non-empty directive name."
      | Some name, None -> Ok (`Command (Type name))
      | None, Some name -> Ok (`Command (Directive name)))
  | [ "--type" ] -> missingValueError "type"
  | [ "--directive" ] -> missingValueError "directive"
  | "--type" :: value :: rest ->
      let* typeName = setOption "type" value typeName in

      parseArguments typeName directiveName rest
  | "--directive" :: value :: rest ->
      let* directiveName = setOption "directive" value directiveName in

      parseArguments typeName directiveName rest
  | argument :: rest -> (
      match
        ( StringPrefix.valueWithoutPrefix ~prefix:"--type=" argument,
          StringPrefix.valueWithoutPrefix ~prefix:"--directive=" argument )
      with
      | Some value, _ ->
          parseArguments typeName directiveName ("--type" :: value :: rest)
      | None, Some value ->
          parseArguments typeName directiveName ("--directive" :: value :: rest)
      | None, None -> usageError ("Invalid schema argument: " ^ argument))

let ofArguments = function
  | [ "schema"; ("--help" | "help") ] -> Ok `Help
  | "schema" :: arguments -> parseArguments None None arguments
  | _ -> Ok `NotSchemaCommand

let filterDirectiveResponse ~directiveName responseBody =
  let replaceField name value fields =
    List.map
      (fun (fieldName, fieldValue) ->
        (fieldName, if fieldName = name then value else fieldValue))
      fields
  in

  try
    let root = Yojson.Safe.from_string responseBody in
    let open Yojson.Safe.Util in
    let rootFields = to_assoc root in

    if List.mem_assoc "errors" rootFields then responseBody
    else
      let data = member "data" root in
      let schema = member "__schema" data in
      let directives = member "directives" schema |> to_list in
      let filtered =
        List.filter
          (fun directive -> member "name" directive = `String directiveName)
          directives
      in
      let schema =
        `Assoc (replaceField "directives" (`List filtered) (to_assoc schema))
      in
      let data = `Assoc (replaceField "__schema" schema (to_assoc data)) in

      `Assoc (replaceField "data" data rootFields)
      |> Yojson.Safe.pretty_to_string
  with Yojson.Json_error _ | Yojson.Safe.Util.Type_error _ -> responseBody

let execute ~headers schemaCommand =
  let operationName, query, variables =
    operationNameQueryTextAndVariables schemaCommand
  in

  GraphQlTransport.executeQuery ~operationName:(Some operationName) ~variables
    ~headers ~query
  >|= fun (statusCode, responseBody) ->
  match schemaCommand with
  | Directive directiveName when statusCode >= 200 && statusCode < 300 ->
      (statusCode, filterDirectiveResponse ~directiveName responseBody)
  | FullSchema | Type _ | Directive _ -> (statusCode, responseBody)
