open GraphQlDocument

type header = Operation of operation | Fragment of string * string

type parserState = {
  document : GraphQlDocument.t;
  header : header option;
  body : body;
  defaultPath : selectionPath;
  currentBranch : branch option;
}

let usageText =
  String.concat "\n"
    [
      "Usage:";
      "  anilist <field> [field-arguments...] [<child-field> \
       [child-arguments...]]... --selection-set <selection[,selection...]>";
      "  anilist schema";
      "  anilist schema --type <Type>";
      "  anilist schema --directive <Directive>";
      "  anilist ... --header 'Authorization: Bearer <token>'";
      "  anilist <operation> [--operation-name <name>] [--variable-definition \
       '$name: Type'] [--selection-set <selection[,selection...]>] [--field \
       <path> ...]";
      "  anilist --operation <query|mutation|subscription[:name]> [...] \
       [--operation <query|mutation|subscription[:name]> ...]";
      "  anilist ... --inline-fragment <Type|./Type|/Type> [--directive \
       <directive>] [--selection-set ...]";
      "  anilist ... --fragment-spread <name|./name|/name> [--directive \
       <directive>]";
      "  anilist ... --fragment <name:Type> [--directive <directive>] \
       [--selection-set ...] [--field ...]";
      "  Operations: query, mutation, subscription";
      "  Canonical GraphQL term: --selection-set";
      "  Compatibility alias: --fields";
      "  Canonical GraphQL term: --fragment-spread";
      "  Compatibility alias: --spread";
      "  Prefix a value with string: to force a GraphQL string literal.";
      "  Prefix a value with enum: to force a GraphQL enum literal.";
      "  Prefix a value with var: to force a GraphQL variable reference.";
      "  Prefix a value with json: to force a JSON/GraphQL literal.";
      "  Use --header 'Name: Value' to send an HTTP header. Repeat it for \
       multiple headers.";
      "  Use --variable name=value to send GraphQL variable values.";
      "  Use --execute-operation-name <name> when the document contains \
       multiple operations.";
      "  Use --field ./path for a field relative to the current selection \
       branch.";
      "  Use --field /path for a field rooted at the current selection set.";
      "  Use --inline-fragment ./Type to nest under the current selection \
       branch.";
      "  Use --fragment-spread ./name to add a spread under the current \
       selection branch.";
      "  Use alias:field in --field paths or --selection-set paths for field \
       aliases.";
      "  Use ...fragmentName inside --selection-set for fragment spreads.";
      "  Use ...on:Type.path inside --selection-set for shorthand inline \
       fragments.";
      "  Use --directive with @directive or directive syntax.";
      "  Use --fragment-definition with a raw GraphQL fragment definition.";
      "";
      "Examples:";
      "  anilist user --name fuwn --selection-set id,name";
      "  anilist query media --id 1 --selection-set id user --name fuwn \
       --selection-set id";
      "  anilist --operation query:Viewer viewer --selection-set id \
       --operation query:UserLookup user --name fuwn --selection-set id \
       --execute-operation-name UserLookup";
      "  anilist query --field media --id 1 --fragment-spread mediaCore \
       --directive include(if: $withCore)";
    ]

let withUsageText message = message ^ "\n\n" ^ usageText
let raiseUsageError message = invalid_arg (withUsageText message)

let isLongOption token =
  String.length token > 2 && String.starts_with ~prefix:"--" token

let splitOnce separator text =
  match String.index_opt text separator with
  | None -> None
  | Some index ->
      let before = String.sub text 0 index in
      let after =
        String.sub text (index + 1) (String.length text - index - 1)
      in

      Some (before, after)

let splitAliasAndFieldName selectionText =
  match String.split_on_char ':' selectionText with
  | [ fieldName ] -> (None, fieldName)
  | [ alias; fieldName ] -> (Some alias, fieldName)
  | _ ->
      raiseUsageError
        (Printf.sprintf "Invalid field path segment %s" selectionText)

let operationTypeOfToken = function
  | "query" -> Some Query
  | "mutation" -> Some Mutation
  | "subscription" -> Some Subscription
  | _ -> None

let optionPairOfToken token remaining =
  let option = String.sub token 2 (String.length token - 2) in

  match (splitOnce '=' option, remaining) with
  | Some pair, _ -> (pair, remaining)
  | None, value :: tail when not (String.starts_with ~prefix:"--" value) ->
      ((option, value), tail)
  | None, _ -> raiseUsageError ("Missing value for option " ^ token)

let variableAssignmentOfText text =
  match splitOnce '=' text with
  | None | Some ("", _) ->
      raiseUsageError "Variable assignments must use name=value syntax."
  | Some (name, value) -> (
      let name = String.trim name in

      if name = "" then raiseUsageError "Variable assignment requires a name.";
      if String.contains name '-' then
        raiseUsageError "Variable names must use GraphQL variable syntax.";

      match CliArgument.valueOfRawValue value with
      | CliArgument.Variable _ ->
          raiseUsageError
            "Variable assignments cannot contain variable references."
      | CliArgument.Enum value -> (name, `String value)
      | CliArgument.Json value -> (name, value))

let fragmentNameAndTypeConditionOfText fragmentText =
  match String.split_on_char ':' fragmentText |> List.map String.trim with
  | [ fragmentName; typeCondition ]
    when fragmentName <> "" && typeCondition <> "" ->
      (fragmentName, typeCondition)
  | _ -> raiseUsageError "Structured fragments require name:Type syntax."

let operationHeaderOfText operationText =
  let operationToken, operationName =
    match String.split_on_char ':' operationText with
    | [ operationToken ] -> (operationToken, None)
    | [ operationToken; operationName ] ->
        (operationToken, Some (String.trim operationName))
    | _ -> raiseUsageError "Operations must use type or type:name syntax."
  in

  match (operationTypeOfToken (String.trim operationToken), operationName) with
  | None, _ ->
      raiseUsageError
        (Printf.sprintf "Unknown operation type %s" operationToken)
  | Some _, Some "" -> raiseUsageError "Operation names cannot be empty."
  | Some operationType, operationName -> (operationType, operationName)

let selection kind = { kind; directives = [] }

let fieldSelectionOfText selectionText =
  let aliasValue, fieldName = splitAliasAndFieldName selectionText in
  let trimmedFieldName = String.trim fieldName in

  if trimmedFieldName = "" then raiseUsageError "Field path cannot be empty."
  else
    let alias =
      match aliasValue with
      | Some alias when String.trim alias <> "" ->
          Some (GraphQlName.lowerCamelCaseOfCliToken (String.trim alias))
      | _ -> None
    in

    selection (Field { alias; name = trimmedFieldName; arguments = [] })

let fieldPathOfText fieldPath =
  fieldPath |> String.split_on_char '.' |> List.map String.trim
  |> List.filter (fun selectionText -> selectionText <> "")
  |> List.map fieldSelectionOfText

let nonemptyFieldPathOfText fieldPath =
  match fieldPathOfText fieldPath with
  | [] -> raiseUsageError "Selection path cannot be empty."
  | fieldPath -> fieldPath

let selectionPathOfText pathText =
  match
    ( StringPrefix.valueWithoutPrefix ~prefix:"...on:" pathText,
      StringPrefix.valueWithoutPrefix ~prefix:"..." pathText )
  with
  | Some inlineFragmentPath, _ -> (
      match splitOnce '.' inlineFragmentPath with
      | Some (typeCondition, fieldPath) when String.trim typeCondition <> "" ->
          let fields = fieldPathOfText fieldPath in

          if fields = [] then
            invalid_arg "Inline fragments require a selection set.";

          selection (InlineFragment (String.trim typeCondition)) :: fields
      | _ ->
          invalid_arg
            "Inline fragments require a type condition and selection set")
  | None, Some fragmentSpreadText ->
      let name = String.trim fragmentSpreadText in

      if name = "" then invalid_arg "Fragment spreads require a name.";

      [ selection (FragmentSpread name) ]
  | None, None -> fieldPathOfText pathText

let selectionPathsOfExpression selectionExpression =
  if String.contains selectionExpression '/' then
    invalid_arg
      "Selection paths cannot contain /; scope a path with --field instead.";

  if String.contains selectionExpression '(' then
    [ [ selection (SelectionText (String.trim selectionExpression)) ] ]
  else
    let paths =
      selectionExpression |> String.split_on_char ',' |> List.map String.trim
      |> List.filter (fun path -> path <> "")
    in

    if paths = [] then invalid_arg "Selection set cannot be empty.";

    paths
    |> List.map (fun path ->
        let selectionPath = selectionPathOfText path in

        if selectionPath = [] then invalid_arg "Selection path cannot be empty.";

        selectionPath)

let ensureSelectionPathCanAcceptChildren
    ?(message = "Fragment spreads cannot contain child selections.") path =
  match List.rev path with
  | { kind = FragmentSpread _ | SelectionText _; _ } :: _ ->
      raiseUsageError message
  | { kind = Field _ | InlineFragment _; _ } :: _ | [] -> path

let classifiedBranchPath pathText =
  match
    ( StringPrefix.valueWithoutPrefix ~prefix:"./" pathText,
      StringPrefix.valueWithoutPrefix ~prefix:"/" pathText )
  with
  | Some relativePath, _ -> (`Relative, relativePath)
  | None, Some absolutePath -> (`Absolute, absolutePath)
  | None, None -> (`Default, pathText)

let currentBranchPathOrRaise parserState ~requiredMessage =
  match parserState.currentBranch with
  | Some branch -> ensureSelectionPathCanAcceptChildren branch.parentPath
  | None -> raiseUsageError requiredMessage

let resolvedFieldPath parserState fieldPath =
  match classifiedBranchPath fieldPath with
  | `Relative, bareFieldPath ->
      currentBranchPathOrRaise parserState
        ~requiredMessage:
          "Relative --field paths require an existing selection branch."
      @ nonemptyFieldPathOfText bareFieldPath
  | `Absolute, bareFieldPath -> nonemptyFieldPathOfText bareFieldPath
  | `Default, bareFieldPath ->
      parserState.defaultPath @ nonemptyFieldPathOfText bareFieldPath

let resolvedFragmentPath ~requiredMessage ~emptyMessage selectionOfName
    parserState fragmentText =
  let parentPath, bareText =
    match classifiedBranchPath fragmentText with
    | `Relative, bareText ->
        (currentBranchPathOrRaise parserState ~requiredMessage, bareText)
    | `Absolute, bareText -> ([], bareText)
    | `Default, bareText -> (
        match parserState.currentBranch with
        | Some branch ->
            (ensureSelectionPathCanAcceptChildren branch.parentPath, bareText)
        | None -> ([], bareText))
  in
  let name = String.trim bareText in

  if name = "" then raiseUsageError emptyMessage
  else parentPath @ [ selectionOfName name ]

let emptyBody = { directiveTexts = []; branches = [] }

let initialState =
  {
    document = { operations = []; selectedOperationName = None; fragments = [] };
    header = None;
    body = emptyBody;
    defaultPath = [];
    currentBranch = None;
  }

let finishBranch state =
  match state.currentBranch with
  | None -> state
  | Some branch ->
      let body = { state.body with branches = branch :: state.body.branches } in

      { state with body; currentBranch = None }

let finishDefinition state =
  let { document; header; body; _ } = finishBranch state in
  let body = { body with branches = List.rev body.branches } in
  let document =
    match header with
    | None -> document
    | Some (Operation operation) ->
        { document with operations = (operation, body) :: document.operations }
    | Some (Fragment (name, typeCondition)) ->
        let fragment = StructuredFragment (name, typeCondition, body) in

        { document with fragments = fragment :: document.fragments }
  in

  { initialState with document }

let startOperation state operationType operationName =
  let operation =
    {
      operationType;
      operationName;
      variableDefinitions = [];
      variableAssignments = [];
    }
  in

  { (finishDefinition state) with header = Some (Operation operation) }

let updateOperation state optionName update =
  match state.header with
  | Some (Operation operation) ->
      { state with header = Some (Operation (update operation)) }
  | Some (Fragment _) | None ->
      raiseUsageError ("--" ^ optionName ^ " requires a current operation.")

let rec extendsPath parent child =
  match (parent, child) with
  | [], _ :: _ -> true
  | first :: rest, next :: tail when first = next -> extendsPath rest tail
  | _ -> false

let branchOfPath parentPath = { parentPath; leafSelectionPaths = [] }

let requireDefinition state =
  if state.header = None then
    raiseUsageError "Selections require a current operation or fragment."

let startBranch state path =
  let state =
    match state.currentBranch with
    | Some { parentPath; leafSelectionPaths = [] }
      when extendsPath parentPath path ->
        state
    | _ -> finishBranch state
  in

  requireDefinition state;

  { state with currentBranch = Some (branchOfPath path) }

let addSelections state text =
  let paths = selectionPathsOfExpression text in

  requireDefinition state;

  match state.currentBranch with
  | None ->
      let branches =
        List.rev_append (List.map branchOfPath paths) state.body.branches
      in

      { state with body = { state.body with branches } }
  | Some branch ->
      ignore
        (ensureSelectionPathCanAcceptChildren
           ~message:"Fragment spreads cannot define a selection set."
           branch.parentPath);

      let leafSelectionPaths = branch.leafSelectionPaths @ paths in

      { state with currentBranch = Some { branch with leafSelectionPaths } }

let requireBranch state message =
  match state.currentBranch with
  | Some branch -> branch
  | None -> raiseUsageError message

let updateLastSelection state branch update =
  match List.rev branch.parentPath with
  | [] -> invalid_arg "Empty selection branch"
  | last :: rest ->
      let parentPath = List.rev (update last :: rest) in
      let defaultPath =
        if state.body.branches = [] && branch.parentPath = state.defaultPath
        then parentPath
        else state.defaultPath
      in

      {
        state with
        defaultPath;
        currentBranch = Some { branch with parentPath };
      }

let addDirective state text =
  let text = String.trim text in

  if text = "" then invalid_arg "Directive text cannot be empty";

  let directive = if text.[0] = '@' then text else "@" ^ text in

  match state.currentBranch with
  | None ->
      if state.header = None then
        raiseUsageError "Directives require a current operation or fragment.";

      let directiveTexts = state.body.directiveTexts @ [ directive ] in

      { state with body = { state.body with directiveTexts } }
  | Some branch ->
      updateLastSelection state branch (fun last ->
          { last with directives = last.directives @ [ directive ] })

let handleOption state name value =
  match name with
  | "operation" ->
      let operationType, operationName = operationHeaderOfText value in

      startOperation state operationType operationName
  | "operation-name" ->
      updateOperation state name (fun operation ->
          { operation with operationName = Some value })
  | "variable-definition" ->
      updateOperation state name (fun operation ->
          {
            operation with
            variableDefinitions = operation.variableDefinitions @ [ value ];
          })
  | "variable" ->
      updateOperation state name (fun operation ->
          {
            operation with
            variableAssignments =
              operation.variableAssignments @ [ variableAssignmentOfText value ];
          })
  | "execute-operation-name" ->
      {
        state with
        document = { state.document with selectedOperationName = Some value };
      }
  | "fragment" ->
      let fragmentName, typeCondition =
        fragmentNameAndTypeConditionOfText value
      in

      {
        (finishDefinition state) with
        header = Some (Fragment (fragmentName, typeCondition));
      }
  | "fragment-definition" ->
      let text = String.trim value in

      if text = "" then invalid_arg "Fragment definition text cannot be empty.";

      let state = finishDefinition state in
      let fragments = FragmentText text :: state.document.fragments in

      { state with document = { state.document with fragments } }
  | "field" -> startBranch state (resolvedFieldPath state value)
  | "inline-fragment" ->
      startBranch state
        (resolvedFragmentPath
           ~requiredMessage:
             "Relative --inline-fragment paths require an existing selection \
              branch."
           ~emptyMessage:"Inline fragments require a type condition."
           (fun name -> selection (InlineFragment name))
           state value)
  | "fragment-spread" | "spread" ->
      startBranch state
        (resolvedFragmentPath
           ~requiredMessage:
             "Relative --fragment-spread paths require an existing selection \
              branch."
           ~emptyMessage:"Fragment spreads require a fragment name."
           (fun name -> selection (FragmentSpread name))
           state value)
  | "selection-set" | "fields" -> addSelections state value
  | "directive" -> addDirective state value
  | "alias" ->
      let branch =
        requireBranch state "--alias requires an existing selection branch."
      in

      updateLastSelection state branch (fun last ->
          match last.kind with
          | Field field ->
              let alias = Some (GraphQlName.lowerCamelCaseOfCliToken value) in

              { last with kind = Field { field with alias } }
          | InlineFragment _ | FragmentSpread _ | SelectionText _ ->
              raiseUsageError
                "--alias requires the current selection branch to end in a \
                 field.")
  | _ ->
      let argument = (name, CliArgument.valueOfRawValue value) in
      let branch =
        requireBranch state
          ("Field argument " ^ name ^ " requires an existing selection branch.")
      in

      updateLastSelection state branch (fun last ->
          match last.kind with
          | Field field ->
              let arguments = field.arguments @ [ argument ] in

              { last with kind = Field { field with arguments } }
          | InlineFragment _ | FragmentSpread _ | SelectionText _ ->
              raiseUsageError
                "Field arguments require the current selection branch to end \
                 in a field.")

let handlePositionalToken state token =
  match (state.currentBranch, state.header) with
  | Some ({ leafSelectionPaths = []; _ } as branch), _ ->
      let parent = ensureSelectionPathCanAcceptChildren branch.parentPath in
      let parentPath = parent @ nonemptyFieldPathOfText token in

      { state with currentBranch = Some { branch with parentPath } }
  | Some _, _ | None, Some (Operation _) ->
      let state = finishBranch state in

      startBranch state (resolvedFieldPath state token)
  | None, (None | Some (Fragment _)) -> (
      match operationTypeOfToken token with
      | Some operationType -> startOperation state operationType None
      | None ->
          let defaultPath = nonemptyFieldPathOfText token in
          let state = startOperation state Query None in

          {
            state with
            defaultPath;
            currentBranch = Some (branchOfPath defaultPath);
          })

let rec hasDuplicateName = function
  | [] -> false
  | name :: remainingNames ->
      List.mem name remainingNames || hasDuplicateName remainingNames

let validate document =
  let operations = document.operations in
  let names =
    List.filter_map (fun (operation, _) -> operation.operationName) operations
  in
  let operationBodies = List.map snd operations in
  let fragmentBodies =
    List.filter_map
      (function
        | StructuredFragment (_, _, body) -> Some body | FragmentText _ -> None)
      document.fragments
  in
  let multiple = List.length operations > 1 in
  let isEmpty body = body.branches = [] in
  let incomplete branch =
    match List.rev branch.parentPath with
    | { kind = InlineFragment _; _ } :: _ -> branch.leafSelectionPaths = []
    | { kind = Field _ | FragmentSpread _ | SelectionText _; _ } :: _ | [] ->
        false
  in

  if operations = [] then raiseUsageError "Missing operation selection."
  else if List.exists isEmpty operationBodies then
    raiseUsageError "Each operation requires a selection set."
  else if List.exists isEmpty fragmentBodies then
    raiseUsageError "Each structured fragment requires a selection set."
  else if
    List.exists
      (fun body -> List.exists incomplete body.branches)
      (operationBodies @ fragmentBodies)
  then invalid_arg "Inline fragments require a selection set."
  else if hasDuplicateName names then
    raiseUsageError "Operation names must be unique."
  else if multiple && List.length names < List.length operations then
    raiseUsageError
      "Multiple-operation documents require every operation to be named."
  else
    match document.selectedOperationName with
    | Some name when not (List.mem name names) ->
        raiseUsageError
          ("Selected operation " ^ name ^ " does not exist in the document.")
    | None when multiple ->
        raiseUsageError
          "Multiple-operation documents require --execute-operation-name."
    | Some _ | None -> Ok (`Invocation document)

let rec parse state = function
  | [] ->
      let document = (finishDefinition state).document in

      validate
        {
          document with
          operations = List.rev document.operations;
          fragments = List.rev document.fragments;
        }
  | "--help" :: _ -> Ok `Help
  | token :: remaining when isLongOption token ->
      let (name, value), remaining = optionPairOfToken token remaining in

      parse (handleOption state name value) remaining
  | token :: remaining -> parse (handlePositionalToken state token) remaining

let ofArguments = function
  | [] -> Error usageText
  | "help" :: _ -> Ok `Help
  | arguments -> (
      try parse initialState arguments with
      | Invalid_argument message -> Error message
      | Yojson.Json_error message -> Error ("Invalid JSON: " ^ message))
