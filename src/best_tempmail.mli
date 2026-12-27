(** Disposable email inboxes for automated tests.

    {[
      let client = Best_tempmail.create ?api_key:(Sys.getenv_opt "BTM_API_KEY") () in
      Best_tempmail.with_inbox client (fun inbox ->
          sign_up inbox.address;
          let code = Best_tempmail.wait_for_code ~timeout:60. ~filters:[ `Subject "verify" ] client inbox.address in
          print_endline code)
    ]} *)

val version : string
val default_base_url : string

(** {1 Errors} *)

type api_error = {
  status : int;
  message : string;  (** The API's error text, or the raw body when it was not JSON. *)
  request_id : string option;
  retry_after : int option;  (** Seconds, from Retry-After. *)
  upgrade : string option;
}

exception Api_error of api_error
(** The API answered with a non-2xx status. *)

exception No_message of string
(** No matching message arrived in time. *)

exception Extraction_error of { message_id : string option; confidence : string option; text : string }
(** A message arrived but held no code or action link. *)

exception Invalid_signature of string
(** A webhook delivery failed verification. *)

exception Transport_error of string
(** The request never got an answer, or the answer was not JSON. *)

val api_error_to_string : api_error -> string

(** {1 Client} *)

type t

val create : ?api_key:string -> ?base_url:string -> ?timeout:int -> unit -> t
(** [timeout] is one HTTP request, in seconds (default 90). Keep it above 55, the longest a long poll holds. *)

val to_string : t -> string
(** Never contains the key. *)

val pp : Format.formatter -> t -> unit

(** {1 Inboxes} *)

type inbox = { address : string; created_at : string option; expires_at : string option; raw : Yojson.Safe.t }

val create_inbox : ?username:string -> ?domain:string -> ?lifetime_minutes:int -> t -> inbox
val create_inboxes : ?domain:string -> t -> int -> Yojson.Safe.t
val get_inbox : t -> string -> Yojson.Safe.t

val delete_inbox : t -> string -> unit
(** Deleting an inbox that is already gone is not an error. *)

val get_domains : t -> string list

val with_inbox : ?username:string -> ?domain:string -> ?lifetime_minutes:int -> t -> (inbox -> 'a) -> 'a
(** Creates an inbox, runs the function, and deletes the inbox afterwards even if it raised. *)

(** {1 Messages} *)

type message_summary = {
  id : string;
  from : string option;
  to_ : string option;
  subject : string option;
  date : string option;
  has_attachments : bool;
  summary_raw : Yojson.Safe.t;
}

type filter =
  [ `From of string
  | `Subject of string
  | `Q of string
  | `To of string
  | `Body of string
  | `Exclude_from of string
  | `Exclude_subject of string
  | `Attachment_name of string
  | `Attachment_type of string
  | `Has_attachments of bool
  | `Has_code of bool
  | `Has_link of bool
  | `Since of string
  | `Until of string ]
(** Search filters. Strings match case-insensitively. Being typed, a misspelt filter does not compile. *)

type list_option = [ filter | `Limit of int | `Offset of int | `Order of [ `Newest | `Oldest ] ]

val list_messages : ?options:list_option list -> t -> string -> Yojson.Safe.t

val get_message : t -> string -> string -> Yojson.Safe.t
(** The full message: text, html, headers, attachments. *)

val get_otp : t -> string -> string -> Yojson.Safe.t
val get_links : t -> string -> string -> Yojson.Safe.t
val download_attachment : t -> string -> string -> int -> string

(** {1 Waiting} *)

val wait_for_message : ?timeout:float -> ?filters:filter list -> t -> string -> message_summary
(** Waits up to [timeout] seconds (default 60). Looks at mail that already arrived first; with a filter it
    polls the listing, because the long poll cannot filter; the timeout holds across as many requests as it
    takes. Raises {!No_message} when nothing matched in time. *)

val wait_for_otp : ?timeout:float -> ?filters:filter list -> t -> string -> Yojson.Safe.t

val wait_for_code : ?timeout:float -> ?filters:filter list -> t -> string -> string
(** Raises {!Extraction_error} rather than returning an empty code. *)

val wait_for_action_url : ?timeout:float -> ?filters:filter list -> t -> string -> string

(** {1 Account} *)

val get_usage : t -> Yojson.Safe.t
val get_health : t -> Yojson.Safe.t

(** {1 Webhooks} *)

val verify_webhook : ?tolerance:int -> secret:string -> timestamp:string -> signature:string -> string -> Yojson.Safe.t
(** Verifies a delivery and returns the decoded event. The body MUST be the raw bytes as received.
    [tolerance] 0 skips the replay check (tests only); the default is 300 seconds. *)

val hmac_sha256 : key:string -> string -> string

(** {1 Low level} *)

val escape : string -> string
(** Percent-encodes all but unreserved characters, so @ and + survive a path. *)

val request :
  t -> string -> string -> ?query:(string * string) list -> ?body:Yojson.Safe.t -> unit -> string * (string * string) list
(** The plain HTTP layer: raw body and lowercased headers. Raises {!Api_error} for any non-2xx answer. *)
