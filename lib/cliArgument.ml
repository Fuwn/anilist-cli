type value = Json of Yojson.Safe.t | Enum of string | Variable of string

let looksLikeFloat text =
  String.contains text '.' || String.contains text 'e'
  || String.contains text 'E'

let graphQlFloatLiteral value =
  let literal = Yojson.Safe.to_string (`Float value) in

  if looksLikeFloat literal then literal else literal ^ ".0"

let rec graphQlLiteralOfJson = function
  | `Null -> "null"
  | `Bool value -> if value then "true" else "false"
  | `Int value -> string_of_int value
  | `Intlit value -> value
  | `Float value -> graphQlFloatLiteral value
  | `String value -> Yojson.Safe.to_string (`String value)
  | `Assoc pairs ->
      pairs
      |> List.map (fun (name, value) ->
          Printf.sprintf "%s: %s" name (graphQlLiteralOfJson value))
      |> String.concat ", " |> Printf.sprintf "{ %s }"
  | `List values | `Tuple values ->
      values
      |> List.map graphQlLiteralOfJson
      |> String.concat ", " |> Printf.sprintf "[%s]"
  | `Variant (name, None) -> name
  | `Variant (name, Some value) ->
      Printf.sprintf "{ %s: %s }" name (graphQlLiteralOfJson value)

let graphQlLiteralOfValue = function
  | Enum value -> value
  | Variable value ->
      if String.starts_with ~prefix:"$" value then value else "$" ^ value
  | Json value -> graphQlLiteralOfJson value

let inferredJson text =
  match String.lowercase_ascii text with
  | "null" -> `Null
  | "true" -> `Bool true
  | "false" -> `Bool false
  | _ when String.length text > 1 && (text.[0] = '{' || text.[0] = '[') -> (
      try Yojson.Safe.from_string text
      with Yojson.Json_error _ -> `String text)
  | _ when looksLikeFloat text -> (
      match float_of_string_opt text with
      | Some value -> `Float value
      | None -> `String text)
  | _ -> (
      match int_of_string_opt text with
      | Some value -> `Int value
      | None -> `String text)

let rec validateNumbers = function
  | `Float value when not (Float.is_finite value) ->
      invalid_arg "Numbers must be finite."
  | `Assoc fields -> List.iter (fun (_, value) -> validateNumbers value) fields
  | `List values -> List.iter validateNumbers values
  | _ -> ()

let json value =
  validateNumbers value;

  Json value

let valueOfRawValue text =
  let prefixes =
    [
      ("string:", fun value -> Json (`String value));
      ("enum:", fun value -> Enum value);
      ("var:", fun value -> Variable value);
      ("json:", fun value -> json (Yojson.Safe.from_string value));
    ]
  in
  let forced =
    List.find_map
      (fun (prefix, parse) ->
        StringPrefix.valueWithoutPrefix ~prefix text |> Option.map parse)
      prefixes
  in

  match forced with Some value -> value | None -> json (inferredJson text)
