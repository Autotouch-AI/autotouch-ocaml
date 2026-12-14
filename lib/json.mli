(** Minimal RFC 8259 JSON representation, parser, and serializer.

    The polymorphic variant type {!t} is structurally compatible with
    [Yojson.Basic.t]. *)

type t =
  [ `Null
  | `Bool of bool
  | `Int of int
  | `Float of float
  | `String of string
  | `Assoc of (string * t) list
  | `List of t list
  ]

val to_buffer : Buffer.t -> t -> unit
(** Append compact JSON encoding of a value to a buffer. *)

val to_string : t -> string
(** Encode a JSON value as a compact UTF-8 JSON string. *)

val of_string : string -> (t, string) result
(** Parse a UTF-8 RFC 8259 JSON string. *)

val member : string -> t -> t
(** [member key json] returns the value bound to [key] when [json] is an
    [`Assoc], or [`Null] if the key is absent or [json] is not an object. *)

val to_string_opt : t -> string option
(** Extract a string value. *)

val to_bool_opt : t -> bool option
(** Extract a boolean value. *)

val to_int_opt : t -> int option
(** Extract an integer value. *)

val to_list_opt : t -> t list option
(** Extract a list value. *)

val to_assoc_opt : t -> (string * t) list option
(** Extract an object association list. *)
