(** Structured error types and HTTP status helpers for the Autotouch SDK. *)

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

val to_string : t -> string
(** Format an error into a human-readable message. *)

val extract_message : int -> string -> Json.t option -> string
(** Extract an informative error message from an API response body. *)

val is_auth_error : t -> bool
(** [true] when the error is an HTTP 401 {!Api_error}. *)

val is_forbidden : t -> bool
(** [true] when the error is an HTTP 403 {!Api_error}. *)

val is_not_found : t -> bool
(** [true] when the error is an HTTP 404 {!Api_error}. *)

val is_validation_error : t -> bool
(** [true] when the error is a client-side {!Validation_error} or an HTTP
    400 / 422 {!Api_error}. *)

val is_rate_limited : t -> bool
(** [true] when the error is an HTTP 429 {!Api_error}. *)

val is_server_error : t -> bool
(** [true] when the error is an HTTP 5xx {!Api_error}. *)
