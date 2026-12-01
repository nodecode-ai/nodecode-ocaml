(** Wire types and JSON codecs for the {{:https://nodecode.ai/}Nodecode} API.

    Covers {{:https://nodecode.ai/cyber}Cyber v1},
    {{:https://nodecode.ai/docs/models}Decide v1 and Image v1},
    {{:https://nodecode.ai/docs/cyber}chat completions and SSE streaming}, and
    {{:https://nodecode.ai/docs/pricing}live model pricing and account usage}. *)

val default_base_url : string
(** Default production API base URL: ["https://api.nodecode.ai/v1"]. *)

val default_mcp_url : string
(** Default production MCP JSON-RPC URL: ["https://nodecode.ai/mcp"]. *)

val default_env_api_key : string
(** Environment variable read when no explicit API key is given: ["NODECODE_API_KEY"]. *)

val model_cyber_v1 : string
(** ["nodecode-cyber-v1"] - abliterated security reasoning model (1,048,576-token context). *)

val model_decide_v1 : string
(** ["nodecode-decide-v1"] - classifier model (32,768-token context). *)

val model_image_v1 : string
(** ["nodecode-image-v1"] - image generation model. *)

module Role : sig
  type t = System | User | Assistant | Tool | Other of string

  val to_string : t -> string
  val of_string : string -> t
end

type tool_function = {
  name : string;
  description : string option;
  parameters : Yojson.Safe.t option;
  strict : bool option;
}

type tool = {
  type_ : string;
  function_ : tool_function;
}

val make_function_tool :
  name:string ->
  ?description:string ->
  ?parameters:Yojson.Safe.t ->
  ?strict:bool ->
  unit ->
  tool

type tool_call_function = {
  name : string;
  arguments : string;
}

type tool_call = {
  index : int option;
  id : string;
  type_ : string;
  function_ : tool_call_function;
}

module Message : sig
  type t = {
    role : Role.t;
    content : string option;
    reasoning : string option;
    reasoning_content : string option;
    name : string option;
    tool_call_id : string option;
    tool_calls : tool_call list;
  }

  val make :
    role:Role.t ->
    ?content:string ->
    ?reasoning:string ->
    ?reasoning_content:string ->
    ?name:string ->
    ?tool_call_id:string ->
    ?tool_calls:tool_call list ->
    unit ->
    t

  val system : string -> t
  val user : string -> t
  val assistant : string -> t
  val tool_result : tool_call_id:string -> string -> t

  val reasoning_text : t -> string option
  (** Return the reasoning trace, preferring [reasoning] and falling back to
      [reasoning_content]. *)

  val to_yojson : t -> Yojson.Safe.t
  val of_yojson : Yojson.Safe.t -> (t, string) result
end

type response_format = {
  type_ : string;
  json_schema : Yojson.Safe.t option;
}

type stream_options = {
  include_usage : bool;
}

module Chat_request : sig
  type t = {
    model : string;
    messages : Message.t list;
    max_tokens : int option;
    max_completion_tokens : int option;
    temperature : float option;
    top_p : float option;
    stop : string list;
    tools : tool list;
    tool_choice : Yojson.Safe.t option;
    parallel_tool_calls : bool option;
    response_format : response_format option;
    reasoning_effort : string option;
    seed : int option;
    user : string option;
    stream : bool;
    stream_options : stream_options option;
  }

  val make :
    ?model:string ->
    messages:Message.t list ->
    ?max_tokens:int ->
    ?max_completion_tokens:int ->
    ?temperature:float ->
    ?top_p:float ->
    ?stop:string list ->
    ?tools:tool list ->
    ?tool_choice:Yojson.Safe.t ->
    ?parallel_tool_calls:bool ->
    ?response_format:response_format ->
    ?reasoning_effort:string ->
    ?seed:int ->
    ?user:string ->
    ?stream:bool ->
    ?stream_options:stream_options ->
    unit ->
    t

  val to_yojson : t -> Yojson.Safe.t
end

type prompt_tokens_details = {
  cached_tokens : int;
}

type completion_tokens_details = {
  reasoning_tokens : int;
}

type token_usage = {
  prompt_tokens : int;
  completion_tokens : int;
  total_tokens : int;
  prompt_tokens_details : prompt_tokens_details option;
  completion_tokens_details : completion_tokens_details option;
}

type choice = {
  index : int;
  message : Message.t;
  finish_reason : string option;
}

type chat_response = {
  id : string;
  object_ : string;
  created : int64;
  model : string;
  system_fingerprint : string option;
  choices : choice list;
  usage : token_usage option;
}

val chat_response_of_yojson : Yojson.Safe.t -> (chat_response, string) result

module Chunk_delta : sig
  type t = {
    role : Role.t option;
    content : string option;
    reasoning : string option;
    reasoning_content : string option;
    tool_calls : tool_call list;
  }

  val reasoning_text : t -> string option
end

type chunk_choice = {
  index : int;
  delta : Chunk_delta.t;
  finish_reason : string option;
}

type chat_chunk = {
  id : string;
  object_ : string;
  created : int64;
  model : string;
  system_fingerprint : string option;
  choices : chunk_choice list;
  usage : token_usage option;
}

val chat_chunk_of_yojson : Yojson.Safe.t -> (chat_chunk, string) result

type long_context_pricing = {
  over_tokens : int;
  cached_input_times : float;
}

type model_pricing = {
  input_per_million : float option;
  cached_input_per_million : float option;
  output_per_million : float option;
  per_image : float option;
  currency : string option;
  long_context : long_context_pricing option;
}

type model = {
  id : string;
  object_ : string;
  created : int64;
  owned_by : string;
  name : string option;
  kind : string option;
  context_length : int option;
  max_output_tokens : int option;
  pricing : model_pricing option;
}

type onboarding_links = {
  coins_url : string option;
  challenge_url : string option;
  orders_url : string option;
  openapi_url : string option;
  skill_url : string option;
  x402_key_url : string option;
}

type model_list = {
  object_ : string;
  data : model list;
  onboarding : onboarding_links option;
}

val model_of_yojson : Yojson.Safe.t -> (model, string) result
val model_list_of_yojson : Yojson.Safe.t -> (model_list, string) result

type plan_usage = {
  name : string;
  label : string;
  requests : int64;
  carried : int64;
  used : float;
  left : float;
  resets_at : string;
  ends_at : string option;
  threads : int;
  running : int;
}

module Balance : sig
  type t = {
    currency : string;
    micros : int64;
  }

  val amount : t -> float
  (** Balance in major currency units ([micros / 1_000_000.0]). *)
end

type house_usage = {
  threads : int;
  running : int;
}

type account_usage = {
  object_ : string;
  plan : plan_usage option;
  balance : Balance.t list;
  pays : string;
  house : house_usage option;
}

val account_usage_of_yojson : Yojson.Safe.t -> (account_usage, string) result

module Image_request : sig
  type t = {
    model : string;
    prompt : string;
    size : string option;
    n : int option;
    response_format : string option;
    seed : int option;
  }

  val make :
    ?model:string ->
    prompt:string ->
    ?size:string ->
    ?n:int ->
    ?response_format:string ->
    ?seed:int ->
    unit ->
    t

  val to_yojson : t -> Yojson.Safe.t
end

module Generated_image : sig
  type t = {
    b64_json : string option;
    url : string option;
    revised_prompt : string option;
  }

  val decode_bytes : t -> (string, string) result
  (** Base64-decode [b64_json] into raw image bytes. *)
end

type image_response = {
  created : int64;
  data : Generated_image.t list;
}

val image_response_of_yojson : Yojson.Safe.t -> (image_response, string) result
