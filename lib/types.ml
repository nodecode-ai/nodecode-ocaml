let default_base_url = "https://api.nodecode.ai/v1"
let default_mcp_url = "https://nodecode.ai/mcp"
let default_env_api_key = "NODECODE_API_KEY"
let model_cyber_v1 = "nodecode-cyber-v1"
let model_decide_v1 = "nodecode-decide-v1"
let model_image_v1 = "nodecode-image-v1"

module Role = struct
  type t = System | User | Assistant | Tool | Other of string

  let to_string = function
    | System -> "system"
    | User -> "user"
    | Assistant -> "assistant"
    | Tool -> "tool"
    | Other s -> s

  let of_string = function
    | "system" -> System
    | "user" -> User
    | "assistant" -> Assistant
    | "tool" -> Tool
    | s -> Other s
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

let make_function_tool ~name ?description ?parameters ?strict () =
  { type_ = "function"; function_ = { name; description; parameters; strict } }

let tool_to_yojson t =
  let fn_fields =
    [ ("name", `String t.function_.name) ]
    @ Json_util.opt_field "description" (fun s -> `String s) t.function_.description
    @ Json_util.opt_field "parameters" (fun j -> j) t.function_.parameters
    @ Json_util.opt_field "strict" (fun b -> `Bool b) t.function_.strict
  in
  `Assoc [ ("type", `String t.type_); ("function", `Assoc fn_fields) ]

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

let tool_call_to_yojson tc =
  `Assoc
    (Json_util.opt_field "index" (fun i -> `Int i) tc.index
    @ Json_util.non_empty_string_field "id" tc.id
    @ Json_util.non_empty_string_field "type" tc.type_
    @ [
        ( "function",
          `Assoc
            [
              ("name", `String tc.function_.name);
              ("arguments", `String tc.function_.arguments);
            ] );
      ])

let tool_call_of_yojson json =
  let fn_json =
    match Json_util.member "function" json with
    | Some (`Assoc _ as f) -> f
    | _ -> `Assoc []
  in
  {
    index = Json_util.int_opt "index" json;
    id = Json_util.string_or ~default:"" "id" json;
    type_ = Json_util.string_or ~default:"function" "type" json;
    function_ =
      {
        name = Json_util.string_or ~default:"" "name" fn_json;
        arguments = Json_util.string_or ~default:"" "arguments" fn_json;
      };
  }

module Message = struct
  type t = {
    role : Role.t;
    content : string option;
    reasoning : string option;
    reasoning_content : string option;
    name : string option;
    tool_call_id : string option;
    tool_calls : tool_call list;
  }

  let make ~role ?content ?reasoning ?reasoning_content ?name ?tool_call_id
      ?(tool_calls = []) () =
    {
      role;
      content;
      reasoning;
      reasoning_content;
      name;
      tool_call_id;
      tool_calls;
    }

  let system content = make ~role:Role.System ~content ()
  let user content = make ~role:Role.User ~content ()
  let assistant content = make ~role:Role.Assistant ~content ()

  let tool_result ~tool_call_id content =
    make ~role:Role.Tool ~tool_call_id ~content ()

  let reasoning_text m =
    match m.reasoning with
    | Some r when r <> "" -> Some r
    | _ -> (
        match m.reasoning_content with
        | Some r when r <> "" -> Some r
        | _ -> None)

  let to_yojson m =
    `Assoc
      ([ ("role", `String (Role.to_string m.role)) ]
      @ Json_util.opt_field "content" (fun s -> `String s) m.content
      @ Json_util.opt_field "reasoning" (fun s -> `String s) m.reasoning
      @ Json_util.opt_field "reasoning_content"
          (fun s -> `String s)
          m.reasoning_content
      @ Json_util.opt_field "name" (fun s -> `String s) m.name
      @ Json_util.opt_field "tool_call_id" (fun s -> `String s) m.tool_call_id
      @ Json_util.non_empty_list_field "tool_calls" tool_call_to_yojson
          m.tool_calls)

  let of_yojson json =
    match json with
    | `Assoc _ ->
        let role =
          Role.of_string (Json_util.string_or ~default:"assistant" "role" json)
        in
        let tool_calls =
          match Json_util.list_opt "tool_calls" json with
          | Some xs -> List.map tool_call_of_yojson xs
          | None -> []
        in
        Ok
          {
            role;
            content = Json_util.string_opt "content" json;
            reasoning = Json_util.string_opt "reasoning" json;
            reasoning_content = Json_util.string_opt "reasoning_content" json;
            name = Json_util.string_opt "name" json;
            tool_call_id = Json_util.string_opt "tool_call_id" json;
            tool_calls;
          }
    | _ -> Error "expected JSON object for message"
end

type response_format = {
  type_ : string;
  json_schema : Yojson.Safe.t option;
}

let response_format_to_yojson rf =
  `Assoc
    ([ ("type", `String rf.type_) ]
    @ Json_util.opt_field "json_schema" (fun j -> j) rf.json_schema)

type stream_options = {
  include_usage : bool;
}

let stream_options_to_yojson so =
  `Assoc [ ("include_usage", `Bool so.include_usage) ]

module Chat_request = struct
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

  let make ?(model = model_cyber_v1) ~messages ?max_tokens
      ?max_completion_tokens ?temperature ?top_p ?(stop = []) ?(tools = [])
      ?tool_choice ?parallel_tool_calls ?response_format ?reasoning_effort ?seed
      ?user ?(stream = false) ?stream_options () =
    let model = if String.trim model = "" then model_cyber_v1 else model in
    {
      model;
      messages;
      max_tokens;
      max_completion_tokens;
      temperature;
      top_p;
      stop;
      tools;
      tool_choice;
      parallel_tool_calls;
      response_format;
      reasoning_effort;
      seed;
      user;
      stream;
      stream_options;
    }

  let to_yojson r =
    `Assoc
      ([
         ("model", `String r.model);
         ("messages", `List (List.map Message.to_yojson r.messages));
       ]
      @ Json_util.opt_field "max_tokens" (fun i -> `Int i) r.max_tokens
      @ Json_util.opt_field "max_completion_tokens"
          (fun i -> `Int i)
          r.max_completion_tokens
      @ Json_util.opt_field "temperature" (fun f -> `Float f) r.temperature
      @ Json_util.opt_field "top_p" (fun f -> `Float f) r.top_p
      @ Json_util.non_empty_list_field "stop" (fun s -> `String s) r.stop
      @ Json_util.non_empty_list_field "tools" tool_to_yojson r.tools
      @ Json_util.opt_field "tool_choice" (fun j -> j) r.tool_choice
      @ Json_util.opt_field "parallel_tool_calls"
          (fun b -> `Bool b)
          r.parallel_tool_calls
      @ Json_util.opt_field "response_format" response_format_to_yojson
          r.response_format
      @ Json_util.opt_field "reasoning_effort"
          (fun s -> `String s)
          r.reasoning_effort
      @ Json_util.opt_field "seed" (fun i -> `Int i) r.seed
      @ Json_util.opt_field "user" (fun s -> `String s) r.user
      @ (if r.stream then [ ("stream", `Bool true) ] else [])
      @ Json_util.opt_field "stream_options" stream_options_to_yojson
          r.stream_options)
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

let token_usage_of_yojson = function
  | `Assoc _ as json ->
      let prompt_tokens_details =
        match Json_util.member "prompt_tokens_details" json with
        | Some (`Assoc _ as d) ->
            Some { cached_tokens = Json_util.int_or ~default:0 "cached_tokens" d }
        | _ -> None
      in
      let completion_tokens_details =
        match Json_util.member "completion_tokens_details" json with
        | Some (`Assoc _ as d) ->
            Some
              {
                reasoning_tokens =
                  Json_util.int_or ~default:0 "reasoning_tokens" d;
              }
        | _ -> None
      in
      Some
        {
          prompt_tokens = Json_util.int_or ~default:0 "prompt_tokens" json;
          completion_tokens =
            Json_util.int_or ~default:0 "completion_tokens" json;
          total_tokens = Json_util.int_or ~default:0 "total_tokens" json;
          prompt_tokens_details;
          completion_tokens_details;
        }
  | _ -> None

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

let choice_of_yojson json =
  match Json_util.member "message" json with
  | Some msg_json -> (
      match Message.of_yojson msg_json with
      | Ok message ->
          Ok
            {
              index = Json_util.int_or ~default:0 "index" json;
              message;
              finish_reason = Json_util.string_opt "finish_reason" json;
            }
      | Error _ as e -> e)
  | None -> Error "choice missing message object"

let rec map_results f acc = function
  | [] -> Ok (List.rev acc)
  | x :: xs -> (
      match f x with
      | Ok v -> map_results f (v :: acc) xs
      | Error _ as e -> e)

let chat_response_of_yojson = function
  | `Assoc _ as json -> (
      let raw_choices = Option.value ~default:[] (Json_util.list_opt "choices" json) in
      match map_results choice_of_yojson [] raw_choices with
      | Error _ as e -> e
      | Ok choices ->
          let usage =
            match Json_util.member "usage" json with
            | Some u -> token_usage_of_yojson u
            | None -> None
          in
          Ok
            {
              id = Json_util.string_or ~default:"" "id" json;
              object_ =
                Json_util.string_or ~default:"chat.completion" "object" json;
              created = Json_util.int64_or ~default:0L "created" json;
              model = Json_util.string_or ~default:"" "model" json;
              system_fingerprint =
                Json_util.string_opt "system_fingerprint" json;
              choices;
              usage;
            })
  | _ -> Error "expected JSON object for chat completion response"

module Chunk_delta = struct
  type t = {
    role : Role.t option;
    content : string option;
    reasoning : string option;
    reasoning_content : string option;
    tool_calls : tool_call list;
  }

  let reasoning_text d =
    match d.reasoning with
    | Some r when r <> "" -> Some r
    | _ -> (
        match d.reasoning_content with
        | Some r when r <> "" -> Some r
        | _ -> None)

  let of_yojson json =
    let tool_calls =
      match Json_util.list_opt "tool_calls" json with
      | Some xs -> List.map tool_call_of_yojson xs
      | None -> []
    in
    {
      role = Option.map Role.of_string (Json_util.string_opt "role" json);
      content = Json_util.string_opt "content" json;
      reasoning = Json_util.string_opt "reasoning" json;
      reasoning_content = Json_util.string_opt "reasoning_content" json;
      tool_calls;
    }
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

let chunk_choice_of_yojson json =
  let delta_json =
    Option.value ~default:(`Assoc []) (Json_util.member "delta" json)
  in
  {
    index = Json_util.int_or ~default:0 "index" json;
    delta = Chunk_delta.of_yojson delta_json;
    finish_reason = Json_util.string_opt "finish_reason" json;
  }

let chat_chunk_of_yojson = function
  | `Assoc _ as json ->
      let choices =
        Option.value ~default:[] (Json_util.list_opt "choices" json)
        |> List.map chunk_choice_of_yojson
      in
      let usage =
        match Json_util.member "usage" json with
        | Some u -> token_usage_of_yojson u
        | None -> None
      in
      Ok
        {
          id = Json_util.string_or ~default:"" "id" json;
          object_ =
            Json_util.string_or ~default:"chat.completion.chunk" "object" json;
          created = Json_util.int64_or ~default:0L "created" json;
          model = Json_util.string_or ~default:"" "model" json;
          system_fingerprint = Json_util.string_opt "system_fingerprint" json;
          choices;
          usage;
        }
  | _ -> Error "expected JSON object for chat completion chunk"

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

let model_pricing_of_yojson = function
  | `Assoc _ as json ->
      let long_context =
        match Json_util.member "long_context" json with
        | Some (`Assoc _ as lc) ->
            Some
              {
                over_tokens = Json_util.int_or ~default:0 "over_tokens" lc;
                cached_input_times =
                  Json_util.float_or ~default:1.0 "cached_input_times" lc;
              }
        | _ -> None
      in
      Some
        {
          input_per_million = Json_util.float_opt "input_per_million" json;
          cached_input_per_million =
            Json_util.float_opt "cached_input_per_million" json;
          output_per_million = Json_util.float_opt "output_per_million" json;
          per_image = Json_util.float_opt "per_image" json;
          currency = Json_util.string_opt "currency" json;
          long_context;
        }
  | _ -> None

let model_of_yojson = function
  | `Assoc _ as json -> (
      match Json_util.string_opt "id" json with
      | None -> Error "model object missing id"
      | Some id ->
          let pricing =
            match Json_util.member "pricing" json with
            | Some p -> model_pricing_of_yojson p
            | None -> None
          in
          Ok
            {
              id;
              object_ = Json_util.string_or ~default:"model" "object" json;
              created = Json_util.int64_or ~default:0L "created" json;
              owned_by = Json_util.string_or ~default:"" "owned_by" json;
              name = Json_util.string_opt "name" json;
              kind = Json_util.string_opt "kind" json;
              context_length = Json_util.int_opt "context_length" json;
              max_output_tokens = Json_util.int_opt "max_output_tokens" json;
              pricing;
            })
  | _ -> Error "expected JSON object for model"

let onboarding_of_yojson = function
  | `Assoc _ as json ->
      Some
        {
          coins_url = Json_util.string_opt "coins_url" json;
          challenge_url = Json_util.string_opt "challenge_url" json;
          orders_url = Json_util.string_opt "orders_url" json;
          openapi_url = Json_util.string_opt "openapi_url" json;
          skill_url = Json_util.string_opt "skill_url" json;
          x402_key_url = Json_util.string_opt "x402_key_url" json;
        }
  | _ -> None

let model_list_of_yojson = function
  | `Assoc _ as json -> (
      let raw_data = Option.value ~default:[] (Json_util.list_opt "data" json) in
      match map_results model_of_yojson [] raw_data with
      | Error _ as e -> e
      | Ok data ->
          let onboarding =
            match Json_util.member "onboarding" json with
            | Some o -> onboarding_of_yojson o
            | None -> None
          in
          Ok
            {
              object_ = Json_util.string_or ~default:"list" "object" json;
              data;
              onboarding;
            })
  | _ -> Error "expected JSON object for model list"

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

module Balance = struct
  type t = {
    currency : string;
    micros : int64;
  }

  let amount b = Int64.to_float b.micros /. 1_000_000.0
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

let plan_usage_of_yojson = function
  | `Assoc _ as json ->
      Some
        {
          name = Json_util.string_or ~default:"" "name" json;
          label = Json_util.string_or ~default:"" "label" json;
          requests = Json_util.int64_or ~default:0L "requests" json;
          carried = Json_util.int64_or ~default:0L "carried" json;
          used = Json_util.float_or ~default:0.0 "used" json;
          left = Json_util.float_or ~default:0.0 "left" json;
          resets_at = Json_util.string_or ~default:"" "resets_at" json;
          ends_at = Json_util.string_opt "ends_at" json;
          threads = Json_util.int_or ~default:0 "threads" json;
          running = Json_util.int_or ~default:0 "running" json;
        }
  | _ -> None

let balance_of_yojson = function
  | `Assoc _ as json ->
      Some
        {
          Balance.currency = Json_util.string_or ~default:"" "currency" json;
          micros = Json_util.int64_or ~default:0L "micros" json;
        }
  | _ -> None

let house_usage_of_yojson = function
  | `Assoc _ as json ->
      Some
        {
          threads = Json_util.int_or ~default:0 "threads" json;
          running = Json_util.int_or ~default:0 "running" json;
        }
  | _ -> None

let account_usage_of_yojson = function
  | `Assoc _ as json ->
      let plan =
        match Json_util.member "plan" json with
        | Some p -> plan_usage_of_yojson p
        | None -> None
      in
      let balance =
        Option.value ~default:[] (Json_util.list_opt "balance" json)
        |> List.filter_map balance_of_yojson
      in
      let house =
        match Json_util.member "house" json with
        | Some h -> house_usage_of_yojson h
        | None -> None
      in
      Ok
        {
          object_ = Json_util.string_or ~default:"usage" "object" json;
          plan;
          balance;
          pays = Json_util.string_or ~default:"" "pays" json;
          house;
        }
  | _ -> Error "expected JSON object for account usage"

module Image_request = struct
  type t = {
    model : string;
    prompt : string;
    size : string option;
    n : int option;
    response_format : string option;
    seed : int option;
  }

  let make ?(model = model_image_v1) ~prompt ?size ?n
      ?(response_format = "b64_json") ?seed () =
    let model = if String.trim model = "" then model_image_v1 else model in
    {
      model;
      prompt;
      size;
      n;
      response_format = Some response_format;
      seed;
    }

  let to_yojson r =
    `Assoc
      ([ ("model", `String r.model); ("prompt", `String r.prompt) ]
      @ Json_util.opt_field "size" (fun s -> `String s) r.size
      @ Json_util.opt_field "n" (fun i -> `Int i) r.n
      @ Json_util.opt_field "response_format"
          (fun s -> `String s)
          r.response_format
      @ Json_util.opt_field "seed" (fun i -> `Int i) r.seed)
end

module Generated_image = struct
  type t = {
    b64_json : string option;
    url : string option;
    revised_prompt : string option;
  }

  let decode_bytes img =
    match img.b64_json with
    | None | Some "" -> Error "image has empty b64_json"
    | Some data -> (
        match Base64.decode data with
        | Ok bytes -> Ok bytes
        | Error (`Msg msg) -> Error ("decode image b64_json: " ^ msg))
end

type image_response = {
  created : int64;
  data : Generated_image.t list;
}

let image_response_of_yojson = function
  | `Assoc _ as json ->
      let data =
        Option.value ~default:[] (Json_util.list_opt "data" json)
        |> List.filter_map (function
             | `Assoc _ as item ->
                 Some
                   {
                     Generated_image.b64_json =
                       Json_util.string_opt "b64_json" item;
                     url = Json_util.string_opt "url" item;
                     revised_prompt = Json_util.string_opt "revised_prompt" item;
                   }
             | _ -> None)
      in
      Ok
        {
          created = Json_util.int64_or ~default:0L "created" json;
          data;
        }
  | _ -> Error "expected JSON object for image generation response"
