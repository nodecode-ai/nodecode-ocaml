let protocol_version = "2025-03-26"

type server_info = {
  name : string;
  version : string;
}

type initialize_result = {
  protocol_version : string;
  server_info : server_info;
  instructions : string option;
  capabilities : Yojson.Safe.t;
}

type tool_def = {
  name : string;
  description : string option;
  input_schema : Yojson.Safe.t;
}

type tools_list_result = {
  tools : tool_def list;
  next_cursor : string option;
}

type content_block = {
  type_ : string;
  text : string option;
  raw : Yojson.Safe.t;
}

type tool_call_result = {
  content : content_block list;
  is_error : bool;
}

let make_request ~id ~method_ ?params () =
  let base =
    [
      ("jsonrpc", `String "2.0");
      ("id", `Int id);
      ("method", `String method_);
    ]
  in
  let fields =
    match params with
    | Some p -> base @ [ ("params", p) ]
    | None -> base
  in
  `Assoc fields

let initialize_request ?(id = 1) ?(client_name = "nodecode-ocaml")
    ?(client_version = "0.1.0") () =
  let params =
    `Assoc
      [
        ("protocolVersion", `String protocol_version);
        ("capabilities", `Assoc []);
        ( "clientInfo",
          `Assoc
            [ ("name", `String client_name); ("version", `String client_version) ]
        );
      ]
  in
  make_request ~id ~method_:"initialize" ~params ()

let tools_list_request ?(id = 2) ?cursor () =
  let params =
    match cursor with
    | Some c -> `Assoc [ ("cursor", `String c) ]
    | None -> `Assoc []
  in
  make_request ~id ~method_:"tools/list" ~params ()

let tools_call_request ?(id = 3) ~name ?(arguments = `Assoc []) () =
  let params = `Assoc [ ("name", `String name); ("arguments", arguments) ] in
  make_request ~id ~method_:"tools/call" ~params ()

let decode_envelope = function
  | `Assoc _ as json -> (
      match Json_util.member "error" json with
      | Some (`Assoc _ as err) ->
          let code = Json_util.int_or ~default:(-32603) "code" err in
          let message =
            Json_util.string_or ~default:"unknown MCP error" "message" err
          in
          let data = Json_util.member "data" err in
          Error (Error.Mcp_error { code; message; data })
      | _ -> (
          match Json_util.member "result" json with
          | Some res -> Ok res
          | None -> Error (Error.Json_error "MCP response missing result")))
  | _ -> Error (Error.Json_error "expected JSON object for MCP response")

let initialize_result_of_yojson = function
  | `Assoc _ as json ->
      let si =
        Option.value ~default:(`Assoc []) (Json_util.member "serverInfo" json)
      in
      let server_info =
        {
          name = Json_util.string_or ~default:"" "name" si;
          version = Json_util.string_or ~default:"" "version" si;
        }
      in
      let capabilities =
        Option.value ~default:(`Assoc []) (Json_util.member "capabilities" json)
      in
      Ok
        {
          protocol_version =
            Json_util.string_or ~default:protocol_version "protocolVersion" json;
          server_info;
          instructions = Json_util.string_opt "instructions" json;
          capabilities;
        }
  | _ -> Error "expected JSON object for MCP initialize result"

let tool_def_of_yojson = function
  | `Assoc _ as json -> (
      match Json_util.string_opt "name" json with
      | None -> None
      | Some name ->
          Some
            {
              name;
              description = Json_util.string_opt "description" json;
              input_schema =
                Option.value ~default:(`Assoc [])
                  (Json_util.member "inputSchema" json);
            })
  | _ -> None

let tools_list_result_of_yojson = function
  | `Assoc _ as json ->
      let tools =
        Option.value ~default:[] (Json_util.list_opt "tools" json)
        |> List.filter_map tool_def_of_yojson
      in
      Ok
        {
          tools;
          next_cursor = Json_util.string_opt "nextCursor" json;
        }
  | _ -> Error "expected JSON object for MCP tools/list result"

let content_block_of_yojson raw =
  match raw with
  | `Assoc _ ->
      {
        type_ = Json_util.string_or ~default:"text" "type" raw;
        text = Json_util.string_opt "text" raw;
        raw;
      }
  | _ -> { type_ = "raw"; text = None; raw }

let tool_call_result_of_yojson = function
  | `Assoc _ as json ->
      let content =
        Option.value ~default:[] (Json_util.list_opt "content" json)
        |> List.map content_block_of_yojson
      in
      let is_error = Option.value ~default:false (Json_util.bool_opt "isError" json) in
      Ok { content; is_error }
  | _ -> Error "expected JSON object for MCP tools/call result"
