(** Pluggable HTTP transport interface and built-in [Cohttp_eio] HTTPS backend. *)

type meth = [ `GET | `POST ]

type request = {
  meth : meth;
  url : string;
  headers : (string * string) list;
  body : string option;
}

type response = {
  status : int;
  headers : (string * string) list;
  body : string;
}

(** Minimal HTTP transport signature accepted by {!Nodecode.Make}. *)
module type S = sig
  type t

  val request : t -> request -> (response, Error.t) result
  (** Perform a single HTTP request and read the complete response body. *)

  val request_stream :
    t ->
    request ->
    on_chunk:(string -> unit) ->
    (int * (string * string) list, Error.t) result
  (** Perform a streaming HTTP request. For 2xx responses, invoke [on_chunk]
      incrementally with raw response chunks and return [(status, headers)].
      For non-2xx responses, implementations may either return
      [Error (Error.Api_error ...)] directly or feed the error body to
      [on_chunk] and return the status code. *)
end

(** Production HTTPS transport powered by [cohttp-eio] and pure OCaml [tls-eio]. *)
module Cohttp_eio_backend : sig
  include S

  val create : sw:Eio.Switch.t -> net:_ Eio.Net.t -> t
  (** Create an HTTPS-capable Eio transport using system CA certificates
      via [ca-certs] and [Mirage_crypto_rng_unix.use_default ()]. *)
end
