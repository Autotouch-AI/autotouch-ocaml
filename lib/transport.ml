type method_ =
  | GET
  | POST
  | PUT
  | PATCH
  | DELETE

let method_to_string = function
  | GET -> "GET"
  | POST -> "POST"
  | PUT -> "PUT"
  | PATCH -> "PATCH"
  | DELETE -> "DELETE"

type request = {
  meth : method_;
  url : string;
  headers : (string * string) list;
  body : string option;
}

type response = {
  status : int;
  headers : (string * string) list;
  body : string;
}

type t = request -> (response, string) result

let curl_args ~timeout_seconds ~body_file ~header_file (req : request) =
  let base =
    [ "curl"
    ; "-sS"
    ; "--max-time"
    ; string_of_int timeout_seconds
    ; "-X"
    ; method_to_string req.meth
    ; "-D"
    ; header_file
    ]
  in
  let hdr_args =
    List.concat_map
      (fun (k, v) -> [ "-H"; Printf.sprintf "%s: %s" k v ])
      req.headers
  in
  let body_args =
    match body_file with
    | Some path -> [ "--data-binary"; "@" ^ path ]
    | None -> []
  in
  let tail = [ "-w"; "\n%{http_code}"; req.url ] in
  Array.of_list (base @ hdr_args @ body_args @ tail)

let strip_cr s =
  let len = String.length s in
  if len > 0 && s.[len - 1] = '\r' then String.sub s 0 (len - 1) else s

let parse_headers raw =
  let lines = String.split_on_char '\n' raw |> List.map strip_cr in
  let rec collect current latest = function
    | [] ->
      let chosen = if current <> [] then current else latest in
      List.rev chosen
    | line :: rest ->
      if line = "" then
        let next_latest = if current <> [] then current else latest in
        collect [] next_latest rest
      else if String.starts_with ~prefix:"HTTP/" line then
        collect [] latest rest
      else
        match String.index_opt line ':' with
        | None -> collect current latest rest
        | Some idx ->
          let k =
            String.sub line 0 idx |> String.trim |> String.lowercase_ascii
          in
          let v =
            String.sub line (idx + 1) (String.length line - idx - 1)
            |> String.trim
          in
          if k = "" then
            collect current latest rest
          else
            collect ((k, v) :: current) latest rest
  in
  collect [] [] lines

let split_status_from_output output =
  match String.rindex_opt output '\n' with
  | None ->
    (match int_of_string_opt (String.trim output) with
     | Some code when code >= 100 && code <= 599 -> Ok (code, "")
     | _ -> Error "autotouch: unable to parse HTTP status code from curl output")
  | Some idx ->
    let body = String.sub output 0 idx in
    let status_str =
      String.sub output (idx + 1) (String.length output - idx - 1)
      |> String.trim
    in
    (match int_of_string_opt status_str with
     | Some code when code >= 100 && code <= 599 -> Ok (code, body)
     | _ ->
       Error
         (Printf.sprintf
            "autotouch: invalid HTTP status code %S from curl"
            status_str))

let read_all_channel ic =
  let buf = Buffer.create 1024 in
  let chunk = Bytes.create 4096 in
  let rec loop () =
    let n = input ic chunk 0 (Bytes.length chunk) in
    if n = 0 then
      Buffer.contents buf
    else (
      Buffer.add_subbytes buf chunk 0 n;
      loop ())
  in
  loop ()

let read_file path =
  let ic = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in_noerr ic)
    (fun () -> read_all_channel ic)

let write_file path content =
  let oc = open_out_bin path in
  Fun.protect
    ~finally:(fun () -> close_out_noerr oc)
    (fun () -> output_string oc content)

let safe_remove path =
  try Sys.remove path with Sys_error _ -> ()

let curl ?(timeout_seconds = 30) () (req : request) =
  let timeout = if timeout_seconds > 0 then timeout_seconds else 30 in
  let header_file = Filename.temp_file "autotouch-hdr-" ".txt" in
  let body_file =
    match req.body with
    | None -> None
    | Some payload ->
      let path = Filename.temp_file "autotouch-body-" ".json" in
      write_file path payload;
      Some path
  in
  Fun.protect
    ~finally:(fun () ->
      safe_remove header_file;
      Option.iter safe_remove body_file)
    (fun () ->
      let args =
        curl_args ~timeout_seconds:timeout ~body_file ~header_file req
      in
      try
        let ic = Unix.open_process_args_in "curl" args in
        let output =
          try read_all_channel ic
          with exn ->
            ignore (Unix.close_process_in ic);
            raise exn
        in
        match Unix.close_process_in ic with
        | Unix.WEXITED 0 ->
          let headers =
            try parse_headers (read_file header_file)
            with Sys_error _ -> []
          in
          Result.map
            (fun (status, body) -> { status; headers; body })
            (split_status_from_output output)
        | Unix.WEXITED code ->
          Error (Printf.sprintf "autotouch: curl exited with status %d" code)
        | Unix.WSIGNALED sig_num ->
          Error (Printf.sprintf "autotouch: curl terminated by signal %d" sig_num)
        | Unix.WSTOPPED sig_num ->
          Error (Printf.sprintf "autotouch: curl stopped by signal %d" sig_num)
      with
      | Unix.Unix_error (err, fn, _) ->
        Error
          (Printf.sprintf
             "autotouch: transport error in %s: %s"
             fn
             (Unix.error_message err))
      | Sys_error msg ->
        Error ("autotouch: transport error: " ^ msg))
