(** OCaml SDK for the {{:https://nodecode.ai/}Nodecode} inference and MCP API.

    Built for {{:https://nodecode.ai/cyber}Cyber v1} ([nodecode-cyber-v1]),
    {{:https://nodecode.ai/docs/models}Decide v1} ([nodecode-decide-v1]),
    {{:https://nodecode.ai/docs/models}Image v1} ([nodecode-image-v1]), and
    Nodecode's live MCP JSON-RPC endpoint ([https://nodecode.ai/mcp]).

    Operated by Foresight Labs (EU entity) with zero data retention.
    Create API keys at {{:https://nodecode.ai/account/keys}nodecode.ai/account/keys}
    and see the {{:https://nodecode.ai/docs/cyber}Cyber v1 API quickstart} and
    {{:https://nodecode.ai/docs/pricing}pricing guide} for wire details.

    {2 Quickstart}

    {[
      Eio_main.run @@ fun env ->
      Eio.Switch.run @@ fun sw ->
      let client = Nodecode.Client.create ~sw ~net:env#net () in
      match Nodecode.Client.list_models client with
      | Ok list ->
          List.iter (fun (m : Nodecode.Types.model) -> print_endline m.id) list.data
      | Error err ->
          prerr_endline (Nodecode.Error.to_string err)
    ]} *)

module Error = Error
module Types = Types
module Sse = Sse
module Mcp = Mcp
module Transport = Transport

(** Build a Nodecode API client over any {!Transport.S} implementation. *)
module Make (T : Transport.S) : sig
  type t

  val create :
    ?api_key:string ->
    ?base_url:string ->
    ?mcp_url:string ->
    ?user_agent:string ->
    T.t ->
    t
  (** Construct a client over transport [T.t].

      If [api_key] is omitted, reads [NODECODE_API_KEY] from the process
      environment. Public endpoints ({!list_models}, {!get_model},
      {!mcp_initialize}, {!mcp_list_tools}) work without a key. *)

  val chat_completion :
    t -> Types.Chat_request.t -> (Types.chat_response, Error.t) result
  (** Send a non-streaming [POST /v1/chat/completions] request. Forces
      [stream = false]. *)

  val chat_completion_stream :
    t ->
    Types.Chat_request.t ->
    on_chunk:(Types.chat_chunk -> unit) ->
    (unit, Error.t) result
  (** Open a streaming SSE [POST /v1/chat/completions] request and invoke
      [on_chunk] for each decoded {!Types.chat_chunk} until [[DONE]].
      Enables [stream_options.include_usage] automatically when omitted. *)

  val list_models : t -> (Types.model_list, Error.t) result
  (** Fetch [GET /v1/models] with live pricing and onboarding links. Works
      without an API key. *)

  val get_model : t -> string -> (Types.model, Error.t) result
  (** Fetch [GET /v1/models/{id}] for a single model. Works without an API key. *)

  val usage : t -> (Types.account_usage, Error.t) result
  (** Fetch [GET /v1/usage] for the configured API key. *)

  val generate_image :
    t -> Types.Image_request.t -> (Types.image_response, Error.t) result
  (** Send [POST /v1/images/generations] (defaults to [nodecode-image-v1]). *)

  val mcp_initialize :
    ?client_name:string ->
    ?client_version:string ->
    t ->
    (Mcp.initialize_result, Error.t) result
  (** Send an MCP JSON-RPC 2.0 [initialize] call to [mcp_url]
      (default [https://nodecode.ai/mcp]). *)

  val mcp_list_tools :
    ?cursor:string -> t -> (Mcp.tools_list_result, Error.t) result
  (** List tools exposed by the MCP endpoint ([tools/list]). *)

  val mcp_call_tool :
    ?arguments:Yojson.Safe.t ->
    t ->
    name:string ->
    (Mcp.tool_call_result, Error.t) result
  (** Invoke a tool on the MCP endpoint ([tools/call]). *)
end

(** Ready-to-use Eio HTTPS client backed by {!Transport.Cohttp_eio_backend}. *)
module Client : sig
  include module type of Make (Transport.Cohttp_eio_backend)

  val create :
    sw:Eio.Switch.t ->
    net:_ Eio.Net.t ->
    ?api_key:string ->
    ?base_url:string ->
    ?mcp_url:string ->
    ?user_agent:string ->
    unit ->
    t
  (** Create an HTTPS client for {{:https://nodecode.ai/}Nodecode}
      (default [https://api.nodecode.ai/v1] and [https://nodecode.ai/mcp]). *)
end
