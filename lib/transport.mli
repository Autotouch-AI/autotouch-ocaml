(** Pluggable HTTP transport interface for [Autotouch.Client]. *)

type method_ =
  | GET
  | POST
  | PUT
  | PATCH
  | DELETE

val method_to_string : method_ -> string
(** Convert an HTTP method to its uppercase wire representation. *)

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
(** Transport callback taking a {!request} and returning a {!response} or a
    low-level transport error message. *)

val curl_args :
  timeout_seconds:int ->
  body_file:string option ->
  header_file:string ->
  request ->
  string array
(** Build the argument vector passed to [curl] without invoking a shell. *)

val parse_headers : string -> (string * string) list
(** Parse an HTTP response header dump (taking the final response block when
    redirects or [100 Continue] headers are present). *)

val split_status_from_output : string -> (int * string, string) result
(** Split a [curl -w "\n%{http_code}"] response body into [(status, body)]. *)

val curl : ?timeout_seconds:int -> unit -> t
(** Default transport backed by the system [curl] executable invoked directly
    via [Unix.open_process_args_in] (no shell interpolation). *)
