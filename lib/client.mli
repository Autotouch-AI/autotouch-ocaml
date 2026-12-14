(** Client for the Autotouch AI REST API. *)

val default_base_url : string
val sdk_version : string
val default_user_agent : string
val env_api_key : string
val env_base_url : string

type t
(** Authenticated Autotouch API client. *)

val create :
  ?base_url:string ->
  ?timeout_seconds:int ->
  ?user_agent:string ->
  ?transport:Transport.t ->
  api_key:string ->
  unit ->
  (t, Error.t) result
(** Construct an Autotouch API client with an explicit Developer API Key. *)

val from_env :
  ?base_url:string ->
  ?timeout_seconds:int ->
  ?user_agent:string ->
  ?transport:Transport.t ->
  unit ->
  (t, Error.t) result
(** Construct an Autotouch API client using [AUTOTOUCH_API_KEY] and optional
    [AUTOTOUCH_BASE_URL]. *)

val base_url : t -> string
(** Return the normalized API base URL without a trailing slash. *)

val user_agent : t -> string
(** Return the configured [User-Agent] header value. *)

val timeout_seconds : t -> int
(** Return the configured request timeout in seconds. *)

val to_string : t -> string
(** Format client metadata without exposing the API key. *)

val pp : Format.formatter -> t -> unit
(** Pretty-print client metadata without exposing the API key. *)

val percent_encode_segment : string -> string
(** Percent-encode a single URL path segment per RFC 3986. *)

val build_request :
  t ->
  meth:Transport.method_ ->
  path:string ->
  ?body:Json.t ->
  unit ->
  Transport.request
(** Construct an authenticated {!Transport.request} for the given endpoint path. *)

val request :
  t ->
  meth:Transport.method_ ->
  path:string ->
  ?body:Json.t ->
  unit ->
  (Json.t, Error.t) result
(** Execute a raw JSON request against the Autotouch REST API. *)

val auth_check : t -> (Json.t, Error.t) result
(** Verify API key validity and scopes via [GET /auth/check]. *)

val create_lead : t -> Json.t -> (Json.t, Error.t) result
(** Create a lead via [POST /leads/]. *)

val get_lead : t -> string -> (Json.t, Error.t) result
(** Fetch a lead by ID via [GET /leads/{id}]. *)

val update_lead : t -> string -> Json.t -> (Json.t, Error.t) result
(** Update scalar profile fields on an existing lead via [PUT /leads/{id}].

    Contact channel keys ([email], [email_addresses], [phone], [phone_number],
    [primary_phone], [phone_numbers]) and non-scalar values are omitted; use
    {!add_lead_contact_channels} to attach emails or phone numbers. *)

val add_lead_contact_channels :
  t ->
  ?emails:string list ->
  ?phones:string list ->
  string ->
  (Json.t, Error.t) result
(** Attach additional emails and/or phone numbers to a lead via
    [POST /leads/{id}/contact-channels]. *)

val query_leads :
  t ->
  ?search:string ->
  ?filter:Json.t ->
  ?sort:Json.t ->
  ?limit:int ->
  ?cursor:string ->
  ?include_count:bool ->
  ?include_research_data:bool ->
  ?visible_columns:string list ->
  unit ->
  (Json.t, Error.t) result
(** Search, filter, and paginate leads via [POST /leads/query]. *)

val delete_leads : t -> string list -> (Json.t, Error.t) result
(** Delete leads by ID via [POST /leads/delete] using the canonical
    [{"selection":{"mode":"ids","ids":[...]}}] payload. *)

val primary_email : Json.t -> string option
(** Extract a lead's primary email address from [email] or [email_addresses]. *)

val create_company : t -> Json.t -> (Json.t, Error.t) result
(** Create a company via [POST /companies/]. Numeric [employee_count] values are
    coerced to strings as required by the API. *)

val get_company : t -> string -> (Json.t, Error.t) result
(** Fetch a company by ID via [GET /companies/{id}]. *)

val update_company : t -> string -> Json.t -> (Json.t, Error.t) result
(** Update mutable fields on a company via [PATCH /companies/{id}]. The
    immutable [domain] field is omitted automatically and numeric
    [employee_count] values are coerced to strings. *)

val query_companies :
  t ->
  ?search:string ->
  ?qualified_only:bool ->
  ?filter:Json.t ->
  ?sort:string ->
  ?order:string ->
  ?limit:int ->
  ?offset:int ->
  ?cursor:string ->
  ?include_memory:bool ->
  ?columns:string list ->
  unit ->
  (Json.t, Error.t) result
(** Search, filter, and paginate companies via [POST /companies/query]. *)

val delete_companies : t -> string list -> (Json.t, Error.t) result
(** Delete companies by ID via [POST /companies/delete] using the canonical
    [{"selection":{"mode":"ids","ids":[...]}}] payload. *)
