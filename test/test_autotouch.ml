open Autotouch

let tests_run = ref 0
let tests_failed = ref 0

let fail msg =
  incr tests_failed;
  Printf.eprintf "FAIL: %s\n%!" msg

let check cond msg =
  incr tests_run;
  if not cond then fail msg

let check_eq expected actual msg =
  incr tests_run;
  if expected <> actual then
    fail (Printf.sprintf "%s (mismatch)" msg)

let check_str_eq expected actual msg =
  incr tests_run;
  if expected <> actual then
    fail (Printf.sprintf "%s: expected %S, got %S" msg expected actual)

let unwrap_ok = function
  | Ok v -> v
  | Error err ->
    failwith ("unexpected error: " ^ Error.to_string err)

let make_mock_client ?base_url handler =
  let captured = ref [] in
  let transport req =
    captured := !captured @ [ req ];
    handler req
  in
  let client =
    unwrap_ok (Client.create ?base_url ~transport ~api_key:"at_test_key_123" ())
  in
  (client, captured)

let ok_json body =
  Ok
    { Transport.status = 200
    ; headers = [ ("content-type", "application/json") ]
    ; body
    }

let test_json_roundtrip () =
  let sample : Json.t =
    `Assoc
      [ ("null_val", `Null)
      ; ("flag_t", `Bool true)
      ; ("flag_f", `Bool false)
      ; ("count", `Int 42)
      ; ("neg", `Int (-7))
      ; ("ratio", `Float 3.5)
      ; ("text", `String "hello \"world\"\nline2\t\\slash")
      ; ("nested", `List [ `Int 1; `String "two"; `Assoc [ ("k", `Bool true) ] ])
      ]
  in
  let encoded = Json.to_string sample in
  match Json.of_string encoded with
  | Error e -> fail ("json roundtrip failed: " ^ e)
  | Ok parsed ->
    check_eq sample parsed "json roundtrip preserves value";
    check_str_eq
      "hello \"world\"\nline2\t\\slash"
      (Json.member "text" parsed |> Json.to_string_opt |> Option.value ~default:"")
      "json string escape roundtrip"

let test_json_unicode_and_errors () =
  (match Json.of_string {|{"emoji":"\uD83D\uDE80","accent":"\u00e9"}|} with
   | Error e -> fail ("unicode parse failed: " ^ e)
   | Ok v ->
     check_str_eq
       "\xF0\x9F\x9A\x80"
       (Json.member "emoji" v |> Json.to_string_opt |> Option.value ~default:"")
       "surrogate pair decoded to UTF-8";
     check_str_eq
       "\xC3\xA9"
       (Json.member "accent" v |> Json.to_string_opt |> Option.value ~default:"")
       "BMP unicode escape decoded to UTF-8");
  check (Result.is_error (Json.of_string "{invalid")) "rejects invalid JSON";
  check (Result.is_error (Json.of_string "123 trailing")) "rejects trailing garbage"

let test_client_config_and_redaction () =
  (match Client.create ~api_key:"   " () with
   | Error (Error.Config_error _) -> check true "rejects blank api_key"
   | _ -> fail "expected Config_error for blank api_key");
  (match Client.create ~api_key:"key" ~base_url:"   " () with
   | Error (Error.Config_error _) -> check true "rejects blank base_url"
   | _ -> fail "expected Config_error for blank base_url");
  (match Client.create ~api_key:"key" ~timeout_seconds:0 () with
   | Error (Error.Config_error _) -> check true "rejects non-positive timeout"
   | _ -> fail "expected Config_error for zero timeout");
  let client =
    unwrap_ok
      (Client.create
         ~api_key:"super_secret_token"
         ~base_url:"https://app.autotouch.ai/api///"
         ())
  in
  check_str_eq
    "https://app.autotouch.ai/api"
    (Client.base_url client)
    "strips trailing slashes from base_url";
  let shown = Client.to_string client in
  check
    (not (String.contains shown 's' && String.length shown > 100))
    "to_string is compact";
  check
    (shown = {|Autotouch.Client(base_url="https://app.autotouch.ai/api")|})
    "to_string redacts API key"

let test_auth_check () =
  let client, captured =
    make_mock_client (fun _ -> ok_json {|{"authenticated":true,"scopes":["leads:read"]}|})
  in
  let res = unwrap_ok (Client.auth_check client) in
  check_eq
    (Some true)
    (Json.member "authenticated" res |> Json.to_bool_opt)
    "auth_check parses response";
  match !captured with
  | [ req ] ->
    check_eq Transport.GET req.meth "auth_check uses GET";
    check_str_eq "https://app.autotouch.ai/api/auth/check" req.url "auth_check URL";
    check_eq
      (Some "Bearer at_test_key_123")
      (List.assoc_opt "Authorization" req.headers)
      "auth_check sets Bearer header";
    check_eq
      (Some "application/json")
      (List.assoc_opt "Accept" req.headers)
      "auth_check sets Accept header";
    check_eq
      (Some Client.default_user_agent)
      (List.assoc_opt "User-Agent" req.headers)
      "auth_check sets User-Agent header";
    check_eq None (List.assoc_opt "Content-Type" req.headers) "GET omits Content-Type";
    check_eq None req.body "GET has no body"
  | _ -> fail "expected 1 captured request for auth_check"

let test_leads_lifecycle () =
  let client, captured =
    make_mock_client (fun _ -> ok_json {|{"id":"lead_123","email":"alex@acme.com"}|})
  in
  let _ =
    unwrap_ok
      (Client.create_lead
         client
         (`Assoc [ ("email", `String "alex@acme.com"); ("first_name", `String "Alex") ]))
  in
  let _ = unwrap_ok (Client.get_lead client "lead/123 45") in
  let _ =
    unwrap_ok
      (Client.update_lead
         client
         "lead_123"
         (`Assoc
            [ ("title", `String "SVP of Sales")
            ; ("lead_status", `String "active")
            ; ("email", `String "blocked@acme.com")
            ; ("phone", `String "+14155550100")
            ; ("email_addresses", `List [ `String "blocked@acme.com" ])
            ; ("nested_obj", `Assoc [ ("a", `Int 1) ])
            ; ("tags", `List [ `String "vip" ])
            ]))
  in
  let _ =
    unwrap_ok
      (Client.add_lead_contact_channels
         client
         ~emails:[ "  alex.rivera@acme.com "; "" ]
         ~phones:[ "+14155550199" ]
         "lead_123")
  in
  let _ =
    unwrap_ok
      (Client.query_leads
         client
         ~search:"Acme"
         ~limit:10
         ~cursor:"cur_1"
         ~include_count:true
         ~visible_columns:[ "email"; "title" ]
         ())
  in
  let _ = unwrap_ok (Client.delete_leads client [ "lead_1"; " lead_1 "; "lead_2" ]) in
  match !captured with
  | [ r_create; r_get; r_update; r_channels; r_query; r_delete ] ->
    check_eq Transport.POST r_create.meth "create_lead uses POST";
    check_str_eq "https://app.autotouch.ai/api/leads/" r_create.url "create_lead URL";
    check_eq
      (Some "application/json")
      (List.assoc_opt "Content-Type" r_create.headers)
      "create_lead sets Content-Type";

    check_eq Transport.GET r_get.meth "get_lead uses GET";
    check_str_eq
      "https://app.autotouch.ai/api/leads/lead%2F123%2045"
      r_get.url
      "get_lead percent-encodes ID";

    check_eq Transport.PUT r_update.meth "update_lead uses PUT";
    check_str_eq "https://app.autotouch.ai/api/leads/lead_123" r_update.url "update_lead URL";
    let update_json =
      r_update.body |> Option.get |> Json.of_string |> Result.get_ok
    in
    check_eq
      (`Assoc [ ("title", `String "SVP of Sales"); ("lead_status", `String "active") ])
      update_json
      "update_lead keeps only scalar profile fields and omits contact channels";

    check_eq Transport.POST r_channels.meth "add_lead_contact_channels uses POST";
    check_str_eq
      "https://app.autotouch.ai/api/leads/lead_123/contact-channels"
      r_channels.url
      "add_lead_contact_channels URL";
    let ch_json =
      r_channels.body |> Option.get |> Json.of_string |> Result.get_ok
    in
    check_eq
      (`Assoc
         [ ("emails", `List [ `String "alex.rivera@acme.com" ])
         ; ("phones", `List [ `String "+14155550199" ])
         ])
      ch_json
      "add_lead_contact_channels trims and encodes emails and phones";

    check_eq Transport.POST r_query.meth "query_leads uses POST";
    check_str_eq "https://app.autotouch.ai/api/leads/query" r_query.url "query_leads URL";
    let q_json = r_query.body |> Option.get |> Json.of_string |> Result.get_ok in
    check_eq
      (Some 10)
      (q_json |> Json.member "pagination" |> Json.member "limit" |> Json.to_int_opt)
      "query_leads sets pagination.limit";
    check_eq
      (Some "cur_1")
      (q_json |> Json.member "pagination" |> Json.member "cursor" |> Json.to_string_opt)
      "query_leads sets pagination.cursor";
    check_eq
      (Some "Acme")
      (q_json |> Json.member "search" |> Json.to_string_opt)
      "query_leads sets search";

    check_eq Transport.POST r_delete.meth "delete_leads uses POST";
    check_str_eq "https://app.autotouch.ai/api/leads/delete" r_delete.url "delete_leads URL";
    let d_json = r_delete.body |> Option.get |> Json.of_string |> Result.get_ok in
    check_eq
      (`Assoc
         [ ( "selection"
           , `Assoc
               [ ("mode", `String "ids")
               ; ("ids", `List [ `String "lead_1"; `String "lead_2" ])
               ] )
         ])
      d_json
      "delete_leads uses canonical selection payload and deduplicates IDs"
  | _ -> fail "expected 6 captured requests for leads lifecycle"

let test_companies_lifecycle () =
  let client, captured =
    make_mock_client (fun _ -> ok_json {|{"id":"co_123","name":"Acme Corp"}|})
  in
  let _ =
    unwrap_ok
      (Client.create_company
         client
         (`Assoc
            [ ("name", `String "Acme Corp")
            ; ("domain", `String "acme.com")
            ; ("employee_count", `Int 150)
            ]))
  in
  let _ = unwrap_ok (Client.get_company client "co_123") in
  let _ =
    unwrap_ok
      (Client.update_company
         client
         "co_123"
         (`Assoc
            [ ("domain", `String "should-be-omitted.com")
            ; ("industry", `String "B2B Software")
            ; ("employee_count", `Int 200)
            ]))
  in
  let _ =
    unwrap_ok
      (Client.query_companies
         client
         ~search:"Acme"
         ~qualified_only:true
         ~sort:"name"
         ~order:"asc"
         ~limit:20
         ~offset:5
         ())
  in
  let _ = unwrap_ok (Client.delete_companies client [ "co_1"; "co_2" ]) in
  match !captured with
  | [ r_create; r_get; r_update; r_query; r_delete ] ->
    check_eq Transport.POST r_create.meth "create_company uses POST";
    check_str_eq "https://app.autotouch.ai/api/companies/" r_create.url "create_company URL";
    let create_json =
      r_create.body |> Option.get |> Json.of_string |> Result.get_ok
    in
    check_eq
      (Some "150")
      (create_json |> Json.member "employee_count" |> Json.to_string_opt)
      "create_company coerces employee_count to string";

    check_eq Transport.GET r_get.meth "get_company uses GET";
    check_str_eq "https://app.autotouch.ai/api/companies/co_123" r_get.url "get_company URL";

    check_eq Transport.PATCH r_update.meth "update_company uses PATCH";
    check_str_eq
      "https://app.autotouch.ai/api/companies/co_123"
      r_update.url
      "update_company URL";
    let upd_json =
      r_update.body |> Option.get |> Json.of_string |> Result.get_ok
    in
    check_eq `Null (Json.member "domain" upd_json) "update_company omits domain";
    check_eq
      (Some "200")
      (upd_json |> Json.member "employee_count" |> Json.to_string_opt)
      "update_company coerces employee_count to string";

    check_eq Transport.POST r_query.meth "query_companies uses POST";
    check_str_eq
      "https://app.autotouch.ai/api/companies/query"
      r_query.url
      "query_companies URL";
    let q_json = r_query.body |> Option.get |> Json.of_string |> Result.get_ok in
    check_eq
      (Some true)
      (q_json |> Json.member "qualified_only" |> Json.to_bool_opt)
      "query_companies sets qualified_only";
    check_eq
      (Some 20)
      (q_json |> Json.member "limit" |> Json.to_int_opt)
      "query_companies sets limit";

    check_eq Transport.POST r_delete.meth "delete_companies uses POST";
    check_str_eq
      "https://app.autotouch.ai/api/companies/delete"
      r_delete.url
      "delete_companies URL";
    let d_json = r_delete.body |> Option.get |> Json.of_string |> Result.get_ok in
    check_eq
      (`Assoc
         [ ( "selection"
           , `Assoc
               [ ("mode", `String "ids")
               ; ("ids", `List [ `String "co_1"; `String "co_2" ])
               ] )
         ])
      d_json
      "delete_companies uses canonical selection payload"
  | _ -> fail "expected 5 captured requests for companies lifecycle"

let test_primary_email () =
  check_eq
    (Some "direct@acme.com")
    (Client.primary_email (`Assoc [ ("email", `String "direct@acme.com") ]))
    "primary_email prefers direct email";
  check_eq
    (Some "primary@acme.com")
    (Client.primary_email
       (`Assoc
          [ ( "email_addresses"
            , `List
                [ `Assoc [ ("address", `String "first@acme.com"); ("is_primary", `Bool false) ]
                ; `Assoc [ ("address", `String "primary@acme.com"); ("is_primary", `Bool true) ]
                ] )
          ]))
    "primary_email selects is_primary entry";
  check_eq
    (Some "fallback@acme.com")
    (Client.primary_email
       (`Assoc [ ("email_addresses", `List [ `String "fallback@acme.com" ]) ]))
    "primary_email falls back to first string entry";
  check_eq None (Client.primary_email (`Assoc [])) "primary_email returns None when absent"

let test_validation_and_errors () =
  let client, _ = make_mock_client (fun _ -> ok_json "{}") in
  check
    (Result.is_error (Client.get_lead client "   "))
    "rejects empty lead_id";
  check
    (Result.is_error (Client.add_lead_contact_channels client "lead_1"))
    "rejects empty contact channels";
  check
    (Result.is_error (Client.query_leads client ~limit:0 ()))
    "rejects limit < 1";
  check
    (Result.is_error (Client.delete_leads client [ ""; "  " ]))
    "rejects empty delete_leads IDs";

  let status_cases =
    [ (401, {|{"detail":"Invalid API key"}|}, Error.is_auth_error, "Invalid API key")
    ; (403, {|{"message":"Missing scope"}|}, Error.is_forbidden, "Missing scope")
    ; (404, {|{"error":"Lead not found"}|}, Error.is_not_found, "Lead not found")
    ; (422, {|{"detail":[{"msg":"field required"}]}|}, Error.is_validation_error, "field required")
    ; (429, {|{"detail":"Rate limit exceeded"}|}, Error.is_rate_limited, "Rate limit exceeded")
    ; (503, "Service Unavailable", Error.is_server_error, "Service Unavailable")
    ]
  in
  List.iter
    (fun (status, body, pred, expected_msg) ->
      let err_client, _ =
        make_mock_client (fun _ -> Ok { Transport.status; headers = []; body })
      in
      match Client.auth_check err_client with
      | Error (Error.Api_error api_err as err) ->
        check (pred err) (Printf.sprintf "status %d predicate matches" status);
        check_str_eq expected_msg api_err.message "extracted error message"
      | _ -> fail (Printf.sprintf "expected Api_error for status %d" status))
    status_cases;

  let bad_json_client, _ =
    make_mock_client (fun _ -> Ok { Transport.status = 200; headers = []; body = "not json" })
  in
  (match Client.auth_check bad_json_client with
   | Error (Error.Decode_error _) -> check true "invalid JSON returns Decode_error"
   | _ -> fail "expected Decode_error");

  let transport_err_client, _ =
    make_mock_client (fun _ -> Error "connection refused")
  in
  match Client.auth_check transport_err_client with
  | Error (Error.Transport_error msg) ->
    check_str_eq "connection refused" msg "propagates transport error"
  | _ -> fail "expected Transport_error"

let test_transport_helpers () =
  let req : Transport.request =
    { meth = Transport.POST
    ; url = "https://app.autotouch.ai/api/leads/"
    ; headers = [ ("Authorization", "Bearer key"); ("Content-Type", "application/json") ]
    ; body = Some {|{"email":"a@b.com"}|}
    }
  in
  let args =
    Transport.curl_args
      ~timeout_seconds:15
      ~body_file:(Some "/tmp/body.json")
      ~header_file:"/tmp/hdr.txt"
      req
    |> Array.to_list
  in
  check (List.mem "POST" args) "curl_args includes HTTP method";
  check (List.mem "@/tmp/body.json" args) "curl_args includes body file";
  check (List.mem "https://app.autotouch.ai/api/leads/" args) "curl_args includes URL";

  let raw_headers =
    "HTTP/1.1 100 Continue\r\n\r\nHTTP/2 200\r\nContent-Type: application/json\r\nX-Request-Id: req_9\r\n\r\n"
  in
  let parsed = Transport.parse_headers raw_headers in
  check_eq
    (Some "application/json")
    (List.assoc_opt "content-type" parsed)
    "parse_headers takes final block and lowercases names";
  check_eq
    (Some "req_9")
    (List.assoc_opt "x-request-id" parsed)
    "parse_headers trims values";

  match Transport.split_status_from_output "{\"ok\":true}\n201" with
  | Ok (201, "{\"ok\":true}") -> check true "split_status_from_output parses status and body"
  | _ -> fail "split_status_from_output failed"

let () =
  test_json_roundtrip ();
  test_json_unicode_and_errors ();
  test_client_config_and_redaction ();
  test_auth_check ();
  test_leads_lifecycle ();
  test_companies_lifecycle ();
  test_primary_email ();
  test_validation_and_errors ();
  test_transport_helpers ();
  Printf.printf "Ran %d assertions (%d failed).\n%!" !tests_run !tests_failed;
  if !tests_failed > 0 then exit 1
