type operationType = Query | Mutation | Subscription

type selectionKind =
  | Field of {
      alias : string option;
      name : string;
      arguments : (string * CliArgument.value) list;
    }
  | FragmentSpread of string
  | InlineFragment of string
  | SelectionText of string

type selection = { kind : selectionKind; directives : string list }
type selectionPath = selection list

type branch = {
  parentPath : selectionPath;
  leafSelectionPaths : selectionPath list;
}

type body = { directiveTexts : string list; branches : branch list }

type operation = {
  operationType : operationType;
  operationName : string option;
  variableDefinitions : string list;
  variableAssignments : (string * Yojson.Safe.t) list;
}

type fragment =
  | FragmentText of string
  | StructuredFragment of string * string * body

type t = {
  operations : (operation * body) list;
  selectedOperationName : string option;
  fragments : fragment list;
}

let selectedVariables document =
  let selected (operation, _) =
    document.selectedOperationName = None
    || operation.operationName = document.selectedOperationName
  in

  match List.find_opt selected document.operations with
  | None | Some ({ variableAssignments = []; _ }, _) -> None
  | Some (operation, _) -> Some (`Assoc operation.variableAssignments)

let renderDirectives directives =
  directives |> List.map (fun directive -> " " ^ directive) |> String.concat ""

let renderArguments = function
  | [] -> ""
  | arguments ->
      arguments
      |> List.map (fun (name, value) ->
          Printf.sprintf "%s: %s"
            (GraphQlName.lowerCamelCaseOfCliToken name)
            (CliArgument.graphQlLiteralOfValue value))
      |> String.concat ", " |> Printf.sprintf "(%s)"

let renderSelection ~atRoot selection =
  let text =
    match selection.kind with
    | Field { alias; name; arguments } ->
        let prefix =
          match alias with Some alias -> alias ^ ": " | None -> ""
        in
        let fieldName =
          if atRoot then GraphQlName.upperCamelCaseOfCliToken name
          else GraphQlName.lowerCamelCaseOfCliToken name
        in

        prefix ^ fieldName ^ renderArguments arguments
    | SelectionText text -> text
    | FragmentSpread name -> "..." ^ name
    | InlineFragment name ->
        "... on " ^ GraphQlName.upperCamelCaseOfCliToken name
  in

  text ^ renderDirectives selection.directives

let renderBranch ~atRoot { parentPath; leafSelectionPaths } =
  let rec renderPath ~atRoot indentation leaves = function
    | [] -> invalid_arg "Selection path cannot be empty."
    | selection :: rest -> (
        let header = indentation ^ renderSelection ~atRoot selection in
        let atRoot =
          match selection.kind with
          | InlineFragment _ -> atRoot
          | Field _ | FragmentSpread _ | SelectionText _ -> false
        in
        let children = renderPath ~atRoot (indentation ^ "  ") in

        match (rest, leaves) with
        | [], [] -> header
        | _ ->
            let contents =
              match rest with
              | [] -> String.concat "\n" (List.map (children []) leaves)
              | _ -> children leaves rest
            in

            Printf.sprintf "%s {\n%s\n%s}" header contents indentation)
  in

  renderPath ~atRoot "  " leafSelectionPaths parentPath

let renderDefinition ~atRoot header { directiveTexts; branches } =
  let selections = List.map (renderBranch ~atRoot) branches in

  Printf.sprintf "%s%s {\n%s\n}" header
    (renderDirectives directiveTexts)
    (String.concat "\n" selections)

let renderOperation (operation, body) =
  let keyword =
    match operation.operationType with
    | Query -> "query"
    | Mutation -> "mutation"
    | Subscription -> "subscription"
  in
  let name =
    match operation.operationName with Some name -> " " ^ name | None -> ""
  in
  let variables =
    match operation.variableDefinitions with
    | [] -> ""
    | definitions -> Printf.sprintf "(%s)" (String.concat ", " definitions)
  in

  renderDefinition ~atRoot:true (keyword ^ name ^ variables) body

let renderFragment = function
  | FragmentText text -> text
  | StructuredFragment (name, typeCondition, body) ->
      let typeName = GraphQlName.upperCamelCaseOfCliToken typeCondition in
      let atRoot =
        typeName = "Query" || typeName = "Mutation" || typeName = "Subscription"
      in
      let header = "fragment " ^ name ^ " on " ^ typeName in

      renderDefinition ~atRoot header body

let render document =
  List.map renderOperation document.operations
  @ List.map renderFragment document.fragments
  |> String.concat "\n\n"
