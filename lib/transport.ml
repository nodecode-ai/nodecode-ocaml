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

module type S = sig
  type t

  val request : t -> request -> (response, Error.t) result

  val request_stream :
    t ->
    request ->
    on_chunk:(string -> unit) ->
    (int * (string * string) list, Error.t) result
end

module Cohttp_eio_backend = struct
  type t = {
    sw : Eio.Switch.t;
    client : Cohttp_eio.Client.t;
  }

  let make_https ~authenticator =
    let tls_config =
      match Tls.Config.client ~authenticator () with
      | Ok cfg -> cfg
      | Error (`Msg msg) -> failwith ("nodecode: TLS configuration error: " ^ msg)
    in
    fun uri raw ->
      let host =
        match Uri.host uri with
        | None -> None
        | Some h -> (
            match Domain_name.of_string h with
            | Error _ -> None
            | Ok dn -> (
                match Domain_name.host dn with
                | Ok host -> Some host
                | Error _ -> None))
      in
      Tls_eio.client_of_flow ?host tls_config raw

  let create ~sw ~net =
    Mirage_crypto_rng_unix.use_default ();
    let authenticator =
      match Ca_certs.authenticator () with
      | Ok auth -> auth
      | Error (`Msg msg) ->
          failwith ("nodecode: failed to load system CA certificates: " ^ msg)
    in
    let client =
      Cohttp_eio.Client.make ~https:(Some (make_https ~authenticator)) net
    in
    { sw; client }

  let cohttp_meth : meth -> Http.Method.t = function
    | `GET -> `GET
    | `POST -> `POST

  let max_body_bytes = 32 * 1024 * 1024
  let max_stream_line_bytes = 4 * 1024 * 1024

  let request t req =
    try
      let uri = Uri.of_string req.url in
      let headers = Http.Header.of_list req.headers in
      let body = Option.map Cohttp_eio.Body.of_string req.body in
      let resp, resp_body =
        Cohttp_eio.Client.call ~sw:t.sw t.client ~headers ?body
          (cohttp_meth req.meth) uri
      in
      let status = Http.Status.to_int (Http.Response.status resp) in
      let resp_headers = Http.Header.to_list (Http.Response.headers resp) in
      let body_str =
        Eio.Buf_read.of_flow ~max_size:max_body_bytes resp_body
        |> Eio.Buf_read.take_all
      in
      Ok { status; headers = resp_headers; body = body_str }
    with exn ->
      Error (Error.Transport_error (Printexc.to_string exn))

  let request_stream t req ~on_chunk =
    try
      let uri = Uri.of_string req.url in
      let headers = Http.Header.of_list req.headers in
      let body = Option.map Cohttp_eio.Body.of_string req.body in
      let resp, resp_body =
        Cohttp_eio.Client.call ~sw:t.sw t.client ~headers ?body
          (cohttp_meth req.meth) uri
      in
      let status = Http.Status.to_int (Http.Response.status resp) in
      let resp_headers = Http.Header.to_list (Http.Response.headers resp) in
      if status >= 400 then
        let err_body =
          Eio.Buf_read.of_flow ~max_size:max_body_bytes resp_body
          |> Eio.Buf_read.take_all
        in
        let request_id =
          Http.Header.get (Http.Response.headers resp) "x-request-id"
        in
        Error (Error.of_http_response ~status ?request_id ~body:err_body ())
      else
        let reader =
          Eio.Buf_read.of_flow ~max_size:max_stream_line_bytes resp_body
        in
        let rec pump () =
          match Eio.Buf_read.line reader with
          | line ->
              on_chunk (line ^ "\n");
              pump ()
          | exception End_of_file -> ()
        in
        pump ();
        Ok (status, resp_headers)
    with exn ->
      Error (Error.Transport_error (Printexc.to_string exn))
end
