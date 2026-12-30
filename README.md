# Autotouch OCaml SDK

[![CI](https://github.com/Autotouch-AI/autotouch-ocaml/actions/workflows/ci.yml/badge.svg)](https://github.com/Autotouch-AI/autotouch-ocaml/actions/workflows/ci.yml)
[![License: MIT](https://img.shields.io/badge/License-MIT-blue.svg)](LICENSE)

Official OCaml SDK for [Autotouch AI](https://www.autotouch.ai).

Autotouch is the outbound harness that puts account research, buying signals, verified emails and mobile numbers, multichannel sequences, a parallel dialer (up to 6 lines at once), and a unified inbox in one workspace—so both AI agents and reps work from the full context, whether you automate outreach or keep rep approval in the loop.

- **Zero external runtime dependencies** — builds on OCaml 4.14+ and 5.x with only Dune and the OCaml standard library (`unix`).
- **Full REST API coverage** — auth checks, leads CRUD, scalar-only lead updates, contact channels, company CRUD, search queries, and canonical bulk deletes.
- **Pluggable HTTP transport** — pass any `Autotouch.Transport.t` function (such as Cohttp, Piaf, Eio, or a mock transport in tests), or use the built-in `Autotouch.Transport.curl` transport.
- **Structured errors** — inspect HTTP status codes, raw bodies, parsed JSON responses, and extracted server error messages via `Autotouch.Error`.

## Installation

Install from opam:

```bash
opam install autotouch
```

Add `autotouch` to your `dune` file:

```lisp
(executable
 (name main)
 (libraries autotouch))
```

## Authentication

Generate a scoped Developer API Key in [Autotouch](https://app.autotouch.ai) (**Settings -> Developer API Keys**). See the [Autotouch documentation](https://www.autotouch.ai/docs) for required scopes (`leads:read`, `leads:write`, `companies:read`, `companies:write`).

Export `AUTOTOUCH_API_KEY` and call `Autotouch.Client.from_env`, or pass your key directly to `Autotouch.Client.create`:

```bash
export AUTOTOUCH_API_KEY="your-api-key"
```

```ocaml
let () =
  match Autotouch.Client.from_env () with
  | Error err -> prerr_endline (Autotouch.Error.to_string err)
  | Ok client ->
    (match Autotouch.Client.auth_check client with
     | Ok json -> print_endline (Autotouch.Json.to_string json)
     | Error err -> prerr_endline (Autotouch.Error.to_string err))
```

## Quickstart

### Leads

```ocaml
open Autotouch

let run client =
  (* Create a lead: POST /leads/ *)
  let lead_payload =
    `Assoc
      [ ("email", `String "alex@acme.com")
      ; ("first_name", `String "Alex")
      ; ("last_name", `String "Rivera")
      ; ("title", `String "VP of Sales")
      ; ("company_name", `String "Acme Corp")
      ; ("company_domain", `String "acme.com")
      ; ("lead_status", `String "qualified")
      ]
  in
  let ( let* ) = Result.bind in
  let* lead = Client.create_lead client lead_payload in
  let lead_id =
    lead |> Json.member "id" |> Json.to_string_opt |> Option.value ~default:""
  in

  (* Fetch a lead: GET /leads/{id} *)
  let* fetched = Client.get_lead client lead_id in
  let _email = Client.primary_email fetched in

  (* Update scalar profile fields only: PUT /leads/{id} *)
  let* _updated =
    Client.update_lead
      client
      lead_id
      (`Assoc [ ("title", `String "SVP of Sales"); ("lead_status", `String "active") ])
  in

  (* Add emails or phone numbers: POST /leads/{id}/contact-channels *)
  let* _channels =
    Client.add_lead_contact_channels
      client
      ~emails:[ "alex.rivera@acme.com" ]
      ~phones:[ "+14155550199" ]
      lead_id
  in

  (* Search and paginate leads: POST /leads/query *)
  let* _results = Client.query_leads client ~search:"Acme" ~limit:25 () in

  (* Bulk delete leads: POST /leads/delete *)
  Client.delete_leads client [ lead_id ]
```

### Companies

```ocaml
open Autotouch

let run_companies client =
  let ( let* ) = Result.bind in
  (* Create a company: POST /companies/ *)
  let* company =
    Client.create_company
      client
      (`Assoc
         [ ("name", `String "Acme Corp")
         ; ("domain", `String "acme.com")
         ; ("industry", `String "B2B Software")
         ; ("employee_count", `Int 150)
         ])
  in
  let company_id =
    company |> Json.member "id" |> Json.to_string_opt |> Option.value ~default:""
  in

  (* Fetch a company: GET /companies/{id} *)
  let* _fetched = Client.get_company client company_id in

  (* Update mutable fields (domain is omitted automatically): PATCH /companies/{id} *)
  let* _updated =
    Client.update_company
      client
      company_id
      (`Assoc [ ("industry", `String "Enterprise SaaS"); ("employee_count", `Int 200) ])
  in

  (* Query companies: POST /companies/query *)
  let* _results =
    Client.query_companies client ~search:"Acme" ~qualified_only:true ~limit:25 ()
  in

  (* Bulk delete companies: POST /companies/delete *)
  Client.delete_companies client [ company_id ]
```

### Custom HTTP Transport

Pass any function matching `Autotouch.Transport.t` (`request -> (response, string) result`) to integrate with Cohttp, Piaf, Eio, or test mocks:

```ocaml
let mock_transport (req : Autotouch.Transport.request) =
  Ok
    { Autotouch.Transport.status = 200
    ; headers = [ ("content-type", "application/json") ]
    ; body = Printf.sprintf {|{"ok":true,"url":"%s"}|} req.url
    }

let client =
  Autotouch.Client.create ~transport:mock_transport ~api_key:"test-key" ()
```

## Development

```bash
dune build
dune runtest
dune build @doc
opam lint autotouch.opam
```

## Links

- Website: [https://www.autotouch.ai](https://www.autotouch.ai)
- Documentation: [https://www.autotouch.ai/docs](https://www.autotouch.ai/docs)
- Source: [https://github.com/Autotouch-AI/autotouch-ocaml](https://github.com/Autotouch-AI/autotouch-ocaml)

## License

MIT — see [LICENSE](LICENSE).
