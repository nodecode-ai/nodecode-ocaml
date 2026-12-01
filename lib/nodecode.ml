module Error = Error
module Types = Types
module Sse = Sse
module Mcp = Mcp
module Transport = Transport

let default_user_agent = "nodecode-ocaml/0.1.0"

let trim_trailing_slashes s =
  let rec loop i =
    if i >= 0 && s.[i] = '/' then loop (i - 1) else String.sub s 0 (i + 1)
  in
  let trimmed = String.trim s in
  if trimmed = "" then "" else loop (String.length trimmed - 1)

let header_opt name headers =
  let needle = String.lowercase_ascii name in
  List.find_map
    (fun (k, v) ->
      if String.lowercase_ascii k = needle then Some v else None)
    headers

module Make (T : Transport.S) = struct
  type t = {
    transport : T.t;
    api_key : string option;
    base_url : string;
    mcp_url : string;
    user_agent : string;
    mutable next_rpc_id : int;
  }

  let create ?api_key ?(base_url = Types.default_base_url)
      ?(mcp_url = Types.default_mcp_url) ?(user_agent = default_user_agent)
      transport =
    let api_key =
      match api_key with
      | Some k ->
          let k = String.trim k in
          if k = "" then None else Some k
      | None -> (
          match Sys.getenv_opt Types.default_env_api_key with
          | Some k ->
              let k = String.trim k in
              if k = "" then None else Some k
          | None -> None)
    in
    let base_url =
      match trim_trailing_slashes base_url with
      | "" -> Types.default_base_url
      | u -> u
    in
    let mcp_url =
      match trim_trailing_slashes mcp_url with
      | "" -> Types.default_mcp_url
      | u -> u
    in
    let user_agent =
      let ua = String.trim user_agent in
      if ua = "" then default_user_agent else ua
    in
    { transport; api_key; base_url; mcp_url; user_agent; next_rpc_id = 1 }

  let next_id t =
    let id = t.next_rpc_id in
    t.next_rpc_id <- id + 1;
    id

  let base_headers t extra =
    let auth =
      match t.api_key with
      | Some k -> [ ("Authorization", "Bearer " ^ k) ]
      | None -> []
    in
    [ ("User-Agent", t.user_agent) ] @ auth @ extra

  let do_json t ~meth ~url ?payload decode =
    let body = Option.map Yojson.Safe.to_string payload in
    let extra =
      [ ("Accept", "application/json") ]
      @
      match body with
      | Some _ -> [ ("Content-Type", "application/json") ]
      | None -> []
    in
    let req : Transport.request =
      { meth; url; headers = base_headers t extra; body }
    in
    match T.request t.transport req with
    | Error _ as e -> e
    | Ok resp -> (
        if resp.status >= 400 then
          let request_id = header_opt "x-request-id" resp.headers in
          Error
            (Error.of_http_response ~status:resp.status ?request_id
               ~body:resp.body ())
        else
          match Json_util.parse_string resp.body with
          | Error msg -> Error (Error.Json_error msg)
          | Ok json -> (
              match decode json with
              | Ok v -> Ok v
              | Error msg -> Error (Error.Json_error msg)))

  let chat_completion t (req : Types.Chat_request.t) =
    let req = { req with stream = false } in
    let payload = Types.Chat_request.to_yojson req in
    do_json t ~meth:`POST ~url:(t.base_url ^ "/chat/completions") ~payload
      Types.chat_response_of_yojson

  let chat_completion_stream t (req : Types.Chat_request.t) ~on_chunk =
    let stream_options =
      match req.stream_options with
      | Some _ as so -> so
      | None -> Some { Types.include_usage = true }
    in
    let req = { req with stream = true; stream_options } in
    let payload = Yojson.Safe.to_string (Types.Chat_request.to_yojson req) in
    let http_req : Transport.request =
      {
        meth = `POST;
        url = t.base_url ^ "/chat/completions";
        headers =
          base_headers t
            [
              ("Content-Type", "application/json");
              ("Accept", "text/event-stream");
            ];
        body = Some payload;
      }
    in
    let parser = Sse.create () in
    let err_ref = ref None in
    let done_ref = ref false in
    let handle_event (ev : Sse.event) =
      if !done_ref || Option.is_some !err_ref then ()
      else if Sse.is_done ev then done_ref := true
      else
        let trimmed = String.trim ev.data in
        if trimmed = "" then ()
        else
          match Json_util.parse_string trimmed with
          | Error msg -> err_ref := Some (Error.Json_error msg)
          | Ok json -> (
              match Types.chat_chunk_of_yojson json with
              | Ok chunk -> on_chunk chunk
              | Error msg -> err_ref := Some (Error.Json_error msg))
    in
    let raw_err_buf = Buffer.create 256 in
    match
      T.request_stream t.transport http_req ~on_chunk:(fun chunk ->
          Buffer.add_string raw_err_buf chunk;
          let events = Sse.feed parser chunk in
          List.iter handle_event events)
    with
    | Error _ as e -> e
    | Ok (status, headers) ->
        if status >= 400 then
          let request_id = header_opt "x-request-id" headers in
          Error
            (Error.of_http_response ~status ?request_id
               ~body:(Buffer.contents raw_err_buf) ())
        else (
          List.iter handle_event (Sse.flush parser);
          match !err_ref with
          | Some e -> Error e
          | None -> Ok ())

  let list_models t =
    do_json t ~meth:`GET ~url:(t.base_url ^ "/models")
      Types.model_list_of_yojson

  let get_model t model_id =
    let id = String.trim model_id in
    if id = "" then Error (Error.Invalid_argument "model_id must not be empty")
    else
      let encoded = Uri.pct_encode ~component:`Path id in
      do_json t ~meth:`GET ~url:(t.base_url ^ "/models/" ^ encoded)
        Types.model_of_yojson

  let usage t =
    do_json t ~meth:`GET ~url:(t.base_url ^ "/usage")
      Types.account_usage_of_yojson

  let generate_image t (req : Types.Image_request.t) =
    if String.trim req.prompt = "" then
      Error (Error.Invalid_argument "prompt must not be empty")
    else
      let payload = Types.Image_request.to_yojson req in
      do_json t ~meth:`POST ~url:(t.base_url ^ "/images/generations") ~payload
        Types.image_response_of_yojson

  let do_mcp t ~payload decode =
    let req : Transport.request =
      {
        meth = `POST;
        url = t.mcp_url;
        headers =
          base_headers t
            [
              ("Content-Type", "application/json");
              ("Accept", "application/json, text/event-stream");
            ];
        body = Some (Yojson.Safe.to_string payload);
      }
    in
    match T.request t.transport req with
    | Error _ as e -> e
    | Ok resp -> (
        if resp.status >= 400 then
          let request_id = header_opt "x-request-id" resp.headers in
          Error
            (Error.of_http_response ~status:resp.status ?request_id
               ~body:resp.body ())
        else
          match Json_util.parse_string resp.body with
          | Error msg -> Error (Error.Json_error msg)
          | Ok json -> (
              match Mcp.decode_envelope json with
              | Error _ as e -> e
              | Ok result_json -> (
                  match decode result_json with
                  | Ok v -> Ok v
                  | Error msg -> Error (Error.Json_error msg))))

  let mcp_initialize ?client_name ?client_version t =
    let payload =
      Mcp.initialize_request ~id:(next_id t) ?client_name ?client_version ()
    in
    do_mcp t ~payload Mcp.initialize_result_of_yojson

  let mcp_list_tools ?cursor t =
    let payload = Mcp.tools_list_request ~id:(next_id t) ?cursor () in
    do_mcp t ~payload Mcp.tools_list_result_of_yojson

  let mcp_call_tool ?arguments t ~name =
    if String.trim name = "" then
      Error (Error.Invalid_argument "tool name must not be empty")
    else
      let payload =
        Mcp.tools_call_request ~id:(next_id t) ~name ?arguments ()
      in
      do_mcp t ~payload Mcp.tool_call_result_of_yojson
end

module Client = struct
  include Make (Transport.Cohttp_eio_backend)

  let create ~sw ~net ?api_key ?base_url ?mcp_url ?user_agent () =
    let transport = Transport.Cohttp_eio_backend.create ~sw ~net in
    create ?api_key ?base_url ?mcp_url ?user_agent transport
end
