(** Model Context Protocol (MCP) JSON-RPC 2.0 wire types and codecs for
    {{:https://nodecode.ai/}Nodecode}'s live MCP server
    ([https://nodecode.ai/mcp]). *)

val protocol_version : string
(** Default MCP protocol version: ["2025-03-26"]. *)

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

val make_request :
  id:int -> method_:string -> ?params:Yojson.Safe.t -> unit -> Yojson.Safe.t
(** Build a JSON-RPC 2.0 request envelope. *)

val initialize_request :
  ?id:int -> ?client_name:string -> ?client_version:string -> unit -> Yojson.Safe.t

val tools_list_request : ?id:int -> ?cursor:string -> unit -> Yojson.Safe.t

val tools_call_request :
  ?id:int -> name:string -> ?arguments:Yojson.Safe.t -> unit -> Yojson.Safe.t

val decode_envelope : Yojson.Safe.t -> (Yojson.Safe.t, Error.t) result
(** Unwrap a JSON-RPC 2.0 response into [Ok result] or [Error (Mcp_error ...)]. *)

val initialize_result_of_yojson :
  Yojson.Safe.t -> (initialize_result, string) result

val tools_list_result_of_yojson :
  Yojson.Safe.t -> (tools_list_result, string) result

val tool_call_result_of_yojson :
  Yojson.Safe.t -> (tool_call_result, string) result
