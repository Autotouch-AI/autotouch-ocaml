let default_base_url = "https://app.autotouch.ai/api"
let sdk_version = "0.1.0"
let default_user_agent = "autotouch-ocaml/" ^ sdk_version
let env_api_key = "AUTOTOUCH_API_KEY"
let env_base_url = "AUTOTOUCH_BASE_URL"

let lead_contact_channel_keys =
  [ "email"
  ; "email_addresses"
  ; "phone"
  ; "phone_number"
  ; "primary_phone"
  ; "phone_numbers"
  ]

type t = {
  api_key : string;
  base_url : string;
  user_agent : string;
  timeout_seconds : int;
  transport : Transport.t;
}

let strip_trailing_slashes s =
  let len = ref (String.length s) in
  while !len > 0 && s.[!len - 1] = '/' do
    decr len
  done;
  String.sub s 0 !len

let create
    ?(base_url = default_base_url)
    ?(timeout_seconds = 30)
    ?(user_agent = default_user_agent)
    ?transport
    ~api_key
    ()
  =
  let clean_key = String.trim api_key in
  let clean_base = strip_trailing_slashes (String.trim base_url) in
  let clean_agent = String.trim user_agent in
  if clean_key = "" then
    Error
      (Error.Config_error
         ("missing API key; pass ~api_key or set " ^ env_api_key))
  else if clean_base = "" then
    Error (Error.Config_error "base_url must not be empty")
  else if timeout_seconds <= 0 then
    Error (Error.Config_error "timeout_seconds must be positive")
  else if clean_agent = "" then
    Error (Error.Config_error "user_agent must not be empty")
  else
    let active_transport =
      match transport with
      | Some fn -> fn
      | None -> Transport.curl ~timeout_seconds ()
    in
    Ok
      { api_key = clean_key
      ; base_url = clean_base
      ; user_agent = clean_agent
      ; timeout_seconds
      ; transport = active_transport
      }

let from_env ?base_url ?timeout_seconds ?user_agent ?transport () =
  let api_key =
    Sys.getenv_opt env_api_key |> Option.value ~default:""
  in
  let resolved_base =
    match base_url with
    | Some b when String.trim b <> "" -> b
    | _ ->
      (match Sys.getenv_opt env_base_url with
       | Some b when String.trim b <> "" -> b
       | _ -> default_base_url)
  in
  create
    ~base_url:resolved_base
    ?timeout_seconds
    ?user_agent
    ?transport
    ~api_key
    ()

let base_url client = client.base_url
let user_agent client = client.user_agent
let timeout_seconds client = client.timeout_seconds

let to_string client =
  Printf.sprintf "Autotouch.Client(base_url=%S)" client.base_url

let pp fmt client = Format.pp_print_string fmt (to_string client)

let is_unreserved c =
  (c >= 'A' && c <= 'Z')
  || (c >= 'a' && c <= 'z')
  || (c >= '0' && c <= '9')
  || c = '-'
  || c = '.'
  || c = '_'
  || c = '~'

let percent_encode_segment s =
  let len = String.length s in
  let buf = Buffer.create (len * 2) in
  for i = 0 to len - 1 do
    let c = s.[i] in
    if is_unreserved c then
      Buffer.add_char buf c
    else
      Buffer.add_string buf (Printf.sprintf "%%%02X" (Char.code c))
  done;
  Buffer.contents buf

let build_request client ~meth ~path ?body () =
  let normalized_path =
    if String.starts_with ~prefix:"/" path then path else "/" ^ path
  in
  let url = client.base_url ^ normalized_path in
  let encoded_body = Option.map Json.to_string body in
  let base_headers =
    [ ("Authorization", "Bearer " ^ client.api_key)
    ; ("Accept", "application/json")
    ; ("User-Agent", client.user_agent)
    ]
  in
  let headers =
    match encoded_body with
    | Some _ -> base_headers @ [ ("Content-Type", "application/json") ]
    | None -> base_headers
  in
  { Transport.meth; url; headers; body = encoded_body }

let request client ~meth ~path ?body () =
  let req = build_request client ~meth ~path ?body () in
  match client.transport req with
  | Error msg -> Error (Error.Transport_error msg)
  | Ok resp ->
    let trimmed = String.trim resp.body in
    let parsed_result =
      if trimmed = "" then
        Ok `Null
      else
        Json.of_string trimmed
    in
    if resp.status < 200 || resp.status >= 300 then
      let response_body =
        match parsed_result with
        | Ok v when trimmed <> "" -> Some v
        | _ -> None
      in
      let message = Error.extract_message resp.status resp.body response_body in
      Error
        (Error.Api_error
           { status = resp.status
           ; message
           ; raw_body = resp.body
           ; response_body
           })
    else
      (match parsed_result with
       | Ok json -> Ok json
       | Error msg ->
         Error (Error.Decode_error { message = msg; raw_body = resp.body }))

let require_non_empty value label =
  let trimmed = String.trim value in
  if trimmed = "" then
    Error (Error.Validation_error (label ^ " must not be empty"))
  else
    Ok trimmed

let normalize_ids ids label =
  let rec dedup seen acc = function
    | [] -> List.rev acc
    | raw :: rest ->
      let trimmed = String.trim raw in
      if trimmed = "" || List.mem trimmed seen then
        dedup seen acc rest
      else
        dedup (trimmed :: seen) (trimmed :: acc) rest
  in
  match dedup [] [] ids with
  | [] ->
    Error
      (Error.Validation_error (label ^ " must contain at least one non-empty ID"))
  | clean -> Ok clean

let coerce_employee_count fields =
  List.map
    (fun (k, v) ->
      if k = "employee_count" then
        match v with
        | `Int n -> (k, `String (string_of_int n))
        | `Float f ->
          let s = Printf.sprintf "%.17g" f in
          (k, `String s)
        | other -> (k, other)
      else
        (k, v))
    fields

let auth_check client =
  request client ~meth:Transport.GET ~path:"/auth/check" ()

let create_lead client payload =
  match payload with
  | `Assoc _ ->
    request client ~meth:Transport.POST ~path:"/leads/" ~body:payload ()
  | _ -> Error (Error.Validation_error "lead payload must be a JSON object")

let get_lead client lead_id =
  Result.bind (require_non_empty lead_id "lead_id") (fun id ->
      request
        client
        ~meth:Transport.GET
        ~path:("/leads/" ^ percent_encode_segment id)
        ())

let is_scalar = function
  | `Null | `Bool _ | `Int _ | `Float _ | `String _ -> true
  | `Assoc _ | `List _ -> false

let update_lead client lead_id payload =
  Result.bind (require_non_empty lead_id "lead_id") (fun id ->
      match payload with
      | `Assoc fields ->
        let filtered =
          List.filter
            (fun (k, v) ->
              (not (List.mem k lead_contact_channel_keys)) && is_scalar v)
            fields
        in
        request
          client
          ~meth:Transport.PUT
          ~path:("/leads/" ^ percent_encode_segment id)
          ~body:(`Assoc filtered)
          ()
      | _ ->
        Error
          (Error.Validation_error "lead update payload must be a JSON object"))

let add_lead_contact_channels client ?(emails = []) ?(phones = []) lead_id =
  Result.bind (require_non_empty lead_id "lead_id") (fun id ->
      let clean_emails =
        List.filter_map
          (fun e ->
            let t = String.trim e in
            if t = "" then None else Some (`String t))
          emails
      in
      let clean_phones =
        List.filter_map
          (fun p ->
            let t = String.trim p in
            if t = "" then None else Some (`String t))
          phones
      in
      if clean_emails = [] && clean_phones = [] then
        Error
          (Error.Validation_error
             "provide at least one non-empty email or phone contact channel")
      else
        let fields =
          (if clean_emails <> [] then [ ("emails", `List clean_emails) ] else [])
          @
          if clean_phones <> [] then [ ("phones", `List clean_phones) ] else []
        in
        request
          client
          ~meth:Transport.POST
          ~path:("/leads/" ^ percent_encode_segment id ^ "/contact-channels")
          ~body:(`Assoc fields)
          ())

let query_leads
    client
    ?search
    ?filter
    ?sort
    ?(limit = 25)
    ?cursor
    ?include_count
    ?include_research_data
    ?(visible_columns = [])
    ()
  =
  if limit < 1 then
    Error (Error.Validation_error "limit must be at least 1")
  else
    let pagination_fields =
      ("limit", `Int limit)
      ::
      (match cursor with
       | Some c when String.trim c <> "" -> [ ("cursor", `String (String.trim c)) ]
       | _ -> [])
    in
    let fields = ref [ ("pagination", `Assoc pagination_fields) ] in
    (match search with
     | Some s when String.trim s <> "" ->
       fields := !fields @ [ ("search", `String (String.trim s)) ]
     | _ -> ());
    Option.iter (fun f -> fields := !fields @ [ ("filter", f) ]) filter;
    Option.iter (fun s -> fields := !fields @ [ ("sort", s) ]) sort;
    Option.iter
      (fun b -> fields := !fields @ [ ("include_count", `Bool b) ])
      include_count;
    Option.iter
      (fun b -> fields := !fields @ [ ("include_research_data", `Bool b) ])
      include_research_data;
    if visible_columns <> [] then
      fields :=
        !fields
        @ [ ("visible_columns", `List (List.map (fun c -> `String c) visible_columns)) ];
    request
      client
      ~meth:Transport.POST
      ~path:"/leads/query"
      ~body:(`Assoc !fields)
      ()

let delete_leads client lead_ids =
  Result.bind (normalize_ids lead_ids "lead_ids") (fun ids ->
      let body =
        `Assoc
          [ ( "selection"
            , `Assoc
                [ ("mode", `String "ids")
                ; ("ids", `List (List.map (fun id -> `String id) ids))
                ] )
          ]
      in
      request client ~meth:Transport.POST ~path:"/leads/delete" ~body ())

let primary_email lead =
  let direct =
    match Json.member "email" lead with
    | `String s ->
      let trimmed = String.trim s in
      if trimmed <> "" then Some trimmed else None
    | _ -> None
  in
  match direct with
  | Some _ -> direct
  | None ->
    (match Json.member "email_addresses" lead with
     | `List entries ->
       let rec scan first = function
         | [] -> first
         | entry :: rest ->
           let addr, is_primary =
             match entry with
             | `String s -> (String.trim s, false)
             | `Assoc _ ->
               let a =
                 match Json.member "address" entry with
                 | `String s -> String.trim s
                 | _ ->
                   (match Json.member "email" entry with
                    | `String s -> String.trim s
                    | _ -> "")
               in
               let p =
                 match Json.member "is_primary" entry with
                 | `Bool b -> b
                 | _ ->
                   (match Json.member "primary" entry with
                    | `Bool b -> b
                    | _ -> false)
               in
               (a, p)
             | _ -> ("", false)
           in
           if addr = "" then
             scan first rest
           else if is_primary then
             Some addr
           else
             let next_first = if Option.is_none first then Some addr else first in
             scan next_first rest
       in
       scan None entries
     | _ -> None)

let create_company client payload =
  match payload with
  | `Assoc fields ->
    let body = `Assoc (coerce_employee_count fields) in
    request client ~meth:Transport.POST ~path:"/companies/" ~body ()
  | _ -> Error (Error.Validation_error "company payload must be a JSON object")

let get_company client company_id =
  Result.bind (require_non_empty company_id "company_id") (fun id ->
      request
        client
        ~meth:Transport.GET
        ~path:("/companies/" ^ percent_encode_segment id)
        ())

let update_company client company_id payload =
  Result.bind (require_non_empty company_id "company_id") (fun id ->
      match payload with
      | `Assoc fields ->
        let filtered =
          fields
          |> List.filter (fun (k, _) -> k <> "domain")
          |> coerce_employee_count
        in
        request
          client
          ~meth:Transport.PATCH
          ~path:("/companies/" ^ percent_encode_segment id)
          ~body:(`Assoc filtered)
          ()
      | _ ->
        Error
          (Error.Validation_error "company update payload must be a JSON object"))

let query_companies
    client
    ?search
    ?(qualified_only = false)
    ?filter
    ?sort
    ?order
    ?(limit = 25)
    ?offset
    ?cursor
    ?include_memory
    ?(columns = [])
    ()
  =
  if limit < 1 then
    Error (Error.Validation_error "limit must be at least 1")
  else
    let fields =
      ref [ ("qualified_only", `Bool qualified_only); ("limit", `Int limit) ]
    in
    (match search with
     | Some s when String.trim s <> "" ->
       fields := !fields @ [ ("search", `String (String.trim s)) ]
     | _ -> ());
    Option.iter (fun f -> fields := !fields @ [ ("filter", f) ]) filter;
    (match sort with
     | Some s when String.trim s <> "" ->
       fields := !fields @ [ ("sort", `String (String.trim s)) ]
     | _ -> ());
    (match order with
     | Some o when String.trim o <> "" ->
       fields := !fields @ [ ("order", `String (String.trim o)) ]
     | _ -> ());
    Option.iter
      (fun n -> fields := !fields @ [ ("offset", `Int n) ])
      offset;
    (match cursor with
     | Some c when String.trim c <> "" ->
       fields := !fields @ [ ("cursor", `String (String.trim c)) ]
     | _ -> ());
    Option.iter
      (fun b -> fields := !fields @ [ ("include_memory", `Bool b) ])
      include_memory;
    if columns <> [] then
      fields :=
        !fields @ [ ("columns", `List (List.map (fun c -> `String c) columns)) ];
    request
      client
      ~meth:Transport.POST
      ~path:"/companies/query"
      ~body:(`Assoc !fields)
      ()

let delete_companies client company_ids =
  Result.bind (normalize_ids company_ids "company_ids") (fun ids ->
      let body =
        `Assoc
          [ ( "selection"
            , `Assoc
                [ ("mode", `String "ids")
                ; ("ids", `List (List.map (fun id -> `String id) ids))
                ] )
          ]
      in
      request client ~meth:Transport.POST ~path:"/companies/delete" ~body ())
