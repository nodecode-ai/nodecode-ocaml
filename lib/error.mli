(** Typed errors returned by the Nodecode API and client transport.

    See {{:https://nodecode.ai/docs/pricing}Nodecode pricing} for [402]
    refill responses and [429] rate-limit behavior. *)

type refill_info = {
  url : string;
  method_ : string;
  auth : string;
  balance_url : string option;
  coins_url : string option;
  openapi_url : string option;
  x402_topup_url : string option;
  min_usd : float option;
}
(** Self-serve refill metadata returned on HTTP [402] insufficient balance errors. *)

type api_error = {
  status_code : int;
  error_type : string option;
  code : string option;
  message : string option;
  param : string option;
  request_id : string option;
  refill : refill_info option;
  raw_body : string;
}
(** Structured error returned on any HTTP 4xx or 5xx API response. *)

type t =
  | Api_error of api_error
  | Json_error of string
  | Transport_error of string
  | Invalid_argument of string
  | Mcp_error of { code : int; message : string; data : Yojson.Safe.t option }

val of_http_response :
  status:int -> ?request_id:string -> body:string -> unit -> t
(** Decode an HTTP error response body into an {!Api_error}. *)

val is_insufficient_balance : t -> bool
(** [true] for HTTP [402] or codes ["insufficient_balance"] / ["topup_required"]. *)

val is_rate_limited : t -> bool
(** [true] for HTTP [429] responses. *)

val is_unauthorized : t -> bool
(** [true] for HTTP [401] responses. *)

val to_string : t -> string
(** Human-readable single-line error description. *)

val pp : Format.formatter -> t -> unit
(** Pretty-printer for {!t}. *)
