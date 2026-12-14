type api_error = {
  status : int;
  message : string;
  raw_body : string;
  response_body : Json.t option;
}

type t =
  | Config_error of string
  | Validation_error of string
  | Transport_error of string
  | Decode_error of {
      message : string;
      raw_body : string;
    }
  | Api_error of api_error

let non_empty_string = function
  | `String s ->
    let trimmed = String.trim s in
    if trimmed = "" then None else Some trimmed
  | _ -> None

let extract_detail_list items =
  let parts =
    List.filter_map
      (fun item ->
        match item with
        | `String s ->
          let trimmed = String.trim s in
          if trimmed = "" then None else Some trimmed
        | `Assoc _ ->
          (match non_empty_string (Json.member "msg" item) with
           | Some m -> Some m
           | None -> non_empty_string (Json.member "message" item))
        | _ -> None)
      items
  in
  match parts with
  | [] -> None
  | xs -> Some (String.concat "; " xs)

let extract_message status raw_body response_body =
  let from_json =
    match response_body with
    | Some (`Assoc _ as obj) ->
      (match Json.member "detail" obj with
       | `String _ as s -> non_empty_string s
       | `List items -> extract_detail_list items
       | _ ->
         (match non_empty_string (Json.member "message" obj) with
          | Some m -> Some m
          | None -> non_empty_string (Json.member "error" obj)))
    | _ -> None
  in
  match from_json with
  | Some msg -> msg
  | None ->
    let trimmed = String.trim raw_body in
    if trimmed <> "" then
      trimmed
    else
      Printf.sprintf "HTTP %d" status

let to_string = function
  | Config_error msg -> "autotouch config error: " ^ msg
  | Validation_error msg -> "autotouch validation error: " ^ msg
  | Transport_error msg -> "autotouch transport error: " ^ msg
  | Decode_error { message; _ } -> "autotouch decode error: " ^ message
  | Api_error { status; message; _ } ->
    Printf.sprintf "autotouch API error (%d): %s" status message

let is_auth_error = function
  | Api_error { status = 401; _ } -> true
  | _ -> false

let is_forbidden = function
  | Api_error { status = 403; _ } -> true
  | _ -> false

let is_not_found = function
  | Api_error { status = 404; _ } -> true
  | _ -> false

let is_validation_error = function
  | Validation_error _ -> true
  | Api_error { status = 400 | 422; _ } -> true
  | _ -> false

let is_rate_limited = function
  | Api_error { status = 429; _ } -> true
  | _ -> false

let is_server_error = function
  | Api_error { status; _ } -> status >= 500 && status < 600
  | _ -> false
