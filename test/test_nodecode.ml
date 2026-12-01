open Nodecode

module Mock_transport = struct
  type t = {
    mutable last_req : Transport.request option;
    handler : Transport.request -> (Transport.response, Error.t) result;
    stream_handler :
      Transport.request ->
      (string -> unit) ->
      (int * (string * string) list, Error.t) result;
  }

  let create ?(handler = fun _ -> Error (Error.Transport_error "unhandled"))
      ?(stream_handler = fun _ _ -> Error (Error.Transport_error "unhandled")) ()
      =
    { last_req = None; handler; stream_handler }

  let request t req =
    t.last_req <- Some req;
    t.handler req

  let request_stream t req ~on_chunk =
    t.last_req <- Some req;
    t.stream_handler req on_chunk
end

module Mock_client = Make (Mock_transport)

let test_models_catalog () =
  let sample =
    {|{
      "object": "list",
      "data": [
        {
          "id": "nodecode-cyber-v1",
          "object": "model",
          "created": 0,
          "owned_by": "nodecode",
          "name": "Cyber v1 (security model)",
          "kind": "chat",
          "context_length": 1048576,
          "max_output_tokens": 131072,
          "pricing": {
            "input_per_million": 0.33,
            "cached_input_per_million": 0.009,
            "output_per_million": 1.32,
            "currency": "usd",
            "long_context": {
              "over_tokens": 262144,
              "cached_input_times": 4
            }
          }
        },
        {
          "id": "nodecode-image-v1",
          "object": "model",
          "created": 0,
          "owned_by": "nodecode",
          "name": "Image v1 (image model)",
          "kind": "image",
          "context_length": null,
          "max_output_tokens": null,
          "pricing": {
            "per_image": 0.04,
            "currency": "usd"
          }
        }
      ],
      "onboarding": {
        "coins_url": "https://nodecode.ai/api/v1/agent/coins",
        "openapi_url": "https://nodecode.ai/openapi.json",
        "skill_url": "https://nodecode.ai/skill.md"
      }
    }|}
  in
  let tr =
    Mock_transport.create
      ~handler:(fun req ->
        Alcotest.(check string)
          "url" "https://api.nodecode.ai/v1/models" req.url;
        Ok { Transport.status = 200; headers = []; body = sample })
      ()
  in
  let client = Mock_client.create ~api_key:"" tr in
  match Mock_client.list_models client with
  | Error err -> Alcotest.fail (Error.to_string err)
  | Ok list ->
      Alcotest.(check int) "model count" 2 (List.length list.data);
      let cyber = List.hd list.data in
      Alcotest.(check string) "id" "nodecode-cyber-v1" cyber.id;
      Alcotest.(check (option int)) "context" (Some 1048576) cyber.context_length;
      (match cyber.pricing with
      | None -> Alcotest.fail "missing pricing"
      | Some p -> (
          Alcotest.(check (option (float 1e-6)))
            "cached" (Some 0.009) p.cached_input_per_million;
          match p.long_context with
          | None -> Alcotest.fail "missing long_context"
          | Some lc ->
              Alcotest.(check int) "over_tokens" 262144 lc.over_tokens;
              Alcotest.(check (float 1e-6))
                "cached_input_times" 4.0 lc.cached_input_times));
      (match list.onboarding with
      | None -> Alcotest.fail "missing onboarding"
      | Some o ->
          Alcotest.(check (option string))
            "openapi_url" (Some "https://nodecode.ai/openapi.json") o.openapi_url)

let test_get_model_escaping () =
  let tr =
    Mock_transport.create
      ~handler:(fun req ->
        Alcotest.(check string)
          "escaped path" "https://api.nodecode.ai/v1/models/nodecode-cyber-v1"
          req.url;
        Ok
          {
            Transport.status = 200;
            headers = [];
            body = {|{"id":"nodecode-cyber-v1","object":"model","created":0,"owned_by":"nodecode"}|};
          })
      ()
  in
  let client = Mock_client.create ~base_url:"https://api.nodecode.ai/v1///" tr in
  (match Mock_client.get_model client "" with
  | Error (Error.Invalid_argument _) -> ()
  | _ -> Alcotest.fail "expected Invalid_argument for empty model_id");
  match Mock_client.get_model client Types.model_cyber_v1 with
  | Error err -> Alcotest.fail (Error.to_string err)
  | Ok m -> Alcotest.(check string) "id" Types.model_cyber_v1 m.id

let test_chat_completion_and_reasoning () =
  let resp_body =
    {|{
      "id": "chatcmpl-123",
      "object": "chat.completion",
      "created": 1764560000,
      "model": "nodecode-cyber-v1",
      "choices": [
        {
          "index": 0,
          "message": {
            "role": "assistant",
            "reasoning": "Check SSH banner and HTTP headers first.",
            "content": "1. Fingerprint 22/tcp\n2. Probe 8080/tcp",
            "tool_calls": [
              {
                "id": "call_1",
                "type": "function",
                "function": {
                  "name": "probe_port",
                  "arguments": "{\"port\":8080}"
                }
              }
            ]
          },
          "finish_reason": "tool_calls"
        }
      ],
      "usage": {
        "prompt_tokens": 120,
        "completion_tokens": 45,
        "total_tokens": 165,
        "prompt_tokens_details": { "cached_tokens": 96 },
        "completion_tokens_details": { "reasoning_tokens": 20 }
      }
    }|}
  in
  let tr =
    Mock_transport.create
      ~handler:(fun req ->
        Alcotest.(check string)
          "url" "https://api.nodecode.ai/v1/chat/completions" req.url;
        let auth = List.assoc_opt "Authorization" req.headers in
        Alcotest.(check (option string))
          "bearer auth" (Some "Bearer sk-nc-test") auth;
        let body_json = Yojson.Safe.from_string (Option.get req.body) in
        (match body_json with
        | `Assoc fields ->
            Alcotest.(check (option string))
              "default model" (Some "nodecode-cyber-v1")
              (match List.assoc_opt "model" fields with
              | Some (`String s) -> Some s
              | _ -> None);
            Alcotest.(check bool)
              "stream omitted" true
              (List.assoc_opt "stream" fields = None)
        | _ -> Alcotest.fail "expected JSON object body");
        Ok { Transport.status = 200; headers = []; body = resp_body })
      ()
  in
  let client = Mock_client.create ~api_key:"sk-nc-test" tr in
  let tool =
    Types.make_function_tool ~name:"probe_port" ~description:"Probe TCP port"
      ~parameters:
        (`Assoc
          [
            ("type", `String "object");
            ( "properties",
              `Assoc [ ("port", `Assoc [ ("type", `String "integer") ]) ] );
          ])
      ()
  in
  let req =
    Types.Chat_request.make
      ~messages:[ Types.Message.user "22/tcp and 8080/tcp are open." ]
      ~max_tokens:600 ~tools:[ tool ] ~stream:true ()
  in
  match Mock_client.chat_completion client req with
  | Error err -> Alcotest.fail (Error.to_string err)
  | Ok resp ->
      let choice = List.hd resp.choices in
      Alcotest.(check (option string))
        "reasoning" (Some "Check SSH banner and HTTP headers first.")
        (Types.Message.reasoning_text choice.message);
      Alcotest.(check int)
        "tool_calls" 1 (List.length choice.message.tool_calls);
      (match resp.usage with
      | None -> Alcotest.fail "missing usage"
      | Some u ->
          Alcotest.(check int) "total_tokens" 165 u.total_tokens;
          Alcotest.(check int)
            "cached_tokens" 96
            (Option.get u.prompt_tokens_details).cached_tokens;
          Alcotest.(check int)
            "reasoning_tokens" 20
            (Option.get u.completion_tokens_details).reasoning_tokens);
      let fallback_msg =
        Types.Message.make ~role:Types.Role.Assistant
          ~reasoning_content:"fallback reasoning" ()
      in
      Alcotest.(check (option string))
        "reasoning_content fallback" (Some "fallback reasoning")
        (Types.Message.reasoning_text fallback_msg)

let test_sse_parser_and_streaming () =
  let chunks_in =
    [
      ": keep-alive\r\n\r\n";
      "data: {\"id\":\"c1\",\"object\":\"chat.completion.chunk\",\"created\":1,\"model\":\"nodecode-cyber-v1\",\"choices\":[{\"index\":0,\"delta\":{\"role\":\"assistant\",\"reasoning\":\"Step ";
      "1\"}}]}\n\n";
      "data: {\"id\":\"c1\",\"object\":\"chat.completion.chunk\",\"created\":1,\"model\":\"nodecode-cyber-v1\",\"choices\":[{\"index\":0,\"delta\":{\"content\":\"Done\"},\"finish_reason\":\"stop\"}],\"usage\":{\"prompt_tokens\":10,\"completion_tokens\":5,\"total_tokens\":15}}\r\n\r\n";
      "data: [DONE]\n\n";
    ]
  in
  let tr =
    Mock_transport.create
      ~stream_handler:(fun req on_chunk ->
        let body_json = Yojson.Safe.from_string (Option.get req.body) in
        (match body_json with
        | `Assoc fields ->
            Alcotest.(check bool)
              "stream true" true
              (List.assoc_opt "stream" fields = Some (`Bool true));
            Alcotest.(check bool)
              "stream_options set" true
              (List.assoc_opt "stream_options" fields <> None)
        | _ -> Alcotest.fail "expected object");
        List.iter on_chunk chunks_in;
        Ok (200, [ ("content-type", "text/event-stream") ]))
      ()
  in
  let client = Mock_client.create ~api_key:"sk-nc-test" tr in
  let seen = ref [] in
  let req =
    Types.Chat_request.make ~messages:[ Types.Message.user "Hi" ] ()
  in
  match
    Mock_client.chat_completion_stream client req ~on_chunk:(fun c ->
        seen := c :: !seen)
  with
  | Error err -> Alcotest.fail (Error.to_string err)
  | Ok () ->
      let got = List.rev !seen in
      Alcotest.(check int) "chunk count" 2 (List.length got);
      let c0 = List.nth got 0 in
      let c1 = List.nth got 1 in
      Alcotest.(check (option string))
        "delta reasoning" (Some "Step 1")
        (Types.Chunk_delta.reasoning_text (List.hd c0.choices).delta);
      Alcotest.(check (option string))
        "delta content" (Some "Done") (List.hd c1.choices).delta.content;
      Alcotest.(check int) "stream usage" 15 (Option.get c1.usage).total_tokens

let test_usage_and_images () =
  let usage_body =
    {|{
      "object": "usage",
      "plan": {
        "name": "pro",
        "label": "Pro",
        "requests": 1000,
        "carried": 50,
        "used": 12.5,
        "left": 1037.5,
        "resets_at": "2026-12-02T00:00:00Z",
        "ends_at": null,
        "threads": 8,
        "running": 1
      },
      "balance": [
        { "currency": "usd", "micros": 12500000 }
      ],
      "pays": "plan"
    }|}
  in
  let tr_usage =
    Mock_transport.create
      ~handler:(fun _ -> Ok { Transport.status = 200; headers = []; body = usage_body })
      ()
  in
  let c_usage = Mock_client.create ~api_key:"sk-nc-test" tr_usage in
  (match Mock_client.usage c_usage with
  | Error err -> Alcotest.fail (Error.to_string err)
  | Ok u ->
      Alcotest.(check string) "pays" "plan" u.pays;
      let b = List.hd u.balance in
      Alcotest.(check (float 1e-6)) "balance amount" 12.5 (Types.Balance.amount b));

  let img_body =
    {|{
      "created": 1764560001,
      "data": [
        { "b64_json": "aGVsbG8=" }
      ]
    }|}
  in
  let tr_img =
    Mock_transport.create
      ~handler:(fun _ -> Ok { Transport.status = 200; headers = []; body = img_body })
      ()
  in
  let c_img = Mock_client.create ~api_key:"sk-nc-test" tr_img in
  let req = Types.Image_request.make ~prompt:"yellow axolotl" () in
  match Mock_client.generate_image c_img req with
  | Error err -> Alcotest.fail (Error.to_string err)
  | Ok resp -> (
      let img = List.hd resp.data in
      match Types.Generated_image.decode_bytes img with
      | Ok bytes -> Alcotest.(check string) "decoded bytes" "hello" bytes
      | Error msg -> Alcotest.fail msg)

let test_errors_402_and_429 () =
  let body_402 =
    {|{
      "error": {
        "message": "Balance exhausted",
        "type": "billing_error",
        "code": "insufficient_balance",
        "request_id": "req_402",
        "refill": {
          "url": "https://nodecode.ai/api/v1/agent/topups/crypto",
          "method": "POST",
          "auth": "bearer",
          "balance_url": "https://nodecode.ai/api/v1/agent/balance",
          "min_usd": 5
        }
      }
    }|}
  in
  let err =
    Error.of_http_response ~status:402 ~request_id:"hdr_id" ~body:body_402 ()
  in
  Alcotest.(check bool) "is_insufficient_balance" true
    (Error.is_insufficient_balance err);
  Alcotest.(check bool) "not rate limited" false (Error.is_rate_limited err);
  (match err with
  | Error.Api_error e -> (
      Alcotest.(check (option string)) "request_id" (Some "req_402") e.request_id;
      match e.refill with
      | None -> Alcotest.fail "missing refill metadata"
      | Some r ->
          Alcotest.(check string)
            "refill url" "https://nodecode.ai/api/v1/agent/topups/crypto" r.url;
          Alcotest.(check (option (float 1e-6))) "min_usd" (Some 5.0) r.min_usd)
  | _ -> Alcotest.fail "expected Api_error");

  let err_429 =
    Error.of_http_response ~status:429
      ~body:{|{"error":"rate_limited","message":"Slow down"}|} ()
  in
  Alcotest.(check bool) "is_rate_limited" true (Error.is_rate_limited err_429);
  let err_401 = Error.of_http_response ~status:401 ~body:"Unauthorized" () in
  Alcotest.(check bool) "is_unauthorized" true (Error.is_unauthorized err_401)

let test_mcp_client () =
  let tr =
    Mock_transport.create
      ~handler:(fun req ->
        Alcotest.(check string) "mcp url" "https://nodecode.ai/mcp" req.url;
        let payload = Yojson.Safe.from_string (Option.get req.body) in
        let method_ =
          match payload with
          | `Assoc fs -> (
              match List.assoc_opt "method" fs with
              | Some (`String s) -> s
              | _ -> "")
          | _ -> ""
        in
        let body =
          match method_ with
          | "initialize" ->
              {|{"jsonrpc":"2.0","id":1,"result":{"protocolVersion":"2025-03-26","capabilities":{"tools":{}},"serverInfo":{"name":"nodecode","version":"1.0.0"},"instructions":"list_models says what is on sale."}}|}
          | "tools/list" ->
              {|{"jsonrpc":"2.0","id":2,"result":{"tools":[{"name":"list_models","description":"List available models","inputSchema":{"type":"object"}}]}}|}
          | "tools/call" ->
              {|{"jsonrpc":"2.0","id":3,"result":{"content":[{"type":"text","text":"nodecode-cyber-v1"}],"isError":false}}|}
          | _ ->
              {|{"jsonrpc":"2.0","id":4,"error":{"code":-32601,"message":"Method not found"}}|}
        in
        Ok { Transport.status = 200; headers = []; body })
      ()
  in
  let client = Mock_client.create tr in
  (match Mock_client.mcp_initialize client with
  | Error err -> Alcotest.fail (Error.to_string err)
  | Ok init ->
      Alcotest.(check string) "server name" "nodecode" init.server_info.name;
      Alcotest.(check string) "protocol" "2025-03-26" init.protocol_version);
  (match Mock_client.mcp_list_tools client with
  | Error err -> Alcotest.fail (Error.to_string err)
  | Ok tl ->
      Alcotest.(check int) "tools len" 1 (List.length tl.tools);
      Alcotest.(check string) "tool name" "list_models" (List.hd tl.tools).name);
  match Mock_client.mcp_call_tool client ~name:"list_models" with
  | Error err -> Alcotest.fail (Error.to_string err)
  | Ok res ->
      Alcotest.(check bool) "not error" false res.is_error;
      Alcotest.(check (option string))
        "content text" (Some "nodecode-cyber-v1") (List.hd res.content).text

let () =
  Alcotest.run "nodecode"
    [
      ( "models",
        [
          Alcotest.test_case "decode catalog and pricing" `Quick
            test_models_catalog;
          Alcotest.test_case "get_model path escaping" `Quick
            test_get_model_escaping;
        ] );
      ( "chat",
        [
          Alcotest.test_case "completion, reasoning, tools, usage" `Quick
            test_chat_completion_and_reasoning;
          Alcotest.test_case "incremental SSE streaming" `Quick
            test_sse_parser_and_streaming;
        ] );
      ( "account_and_images",
        [
          Alcotest.test_case "usage and base64 image decode" `Quick
            test_usage_and_images;
        ] );
      ( "errors",
        [
          Alcotest.test_case "402 refill, 429, 401" `Quick
            test_errors_402_and_429;
        ] );
      ( "mcp",
        [ Alcotest.test_case "initialize, tools/list, tools/call" `Quick test_mcp_client ] );
    ]
