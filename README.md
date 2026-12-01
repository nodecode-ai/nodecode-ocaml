# nodecode

OCaml 5 / Eio SDK for the [Nodecode](https://nodecode.ai/) inference API and live MCP endpoint, built for [Cyber v1](https://nodecode.ai/cyber) (`nodecode-cyber-v1`), Decide v1 (`nodecode-decide-v1`), and Image v1 (`nodecode-image-v1`).

Operated by Foresight Labs (EU entity) with zero data retention.

## Install

```sh
opam install nodecode
```

Requires OCaml 5.2+ and Eio (`cohttp-eio` + pure OCaml `tls-eio`).

## Quickstart

Create an API key (`sk-nc-...`) at [nodecode.ai/account/keys](https://nodecode.ai/account/keys) and export `NODECODE_API_KEY`:

```ocaml
let () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let client = Nodecode.Client.create ~sw ~net:env#net () in
  let req =
    Nodecode.Types.Chat_request.make
      ~model:Nodecode.Types.model_cyber_v1
      ~messages:
        [
          Nodecode.Types.Message.user
            "22/tcp and 8080/tcp are open. What next, in order?";
        ]
      ~max_tokens:600 ()
  in
  match Nodecode.Client.chat_completion client req with
  | Error err -> prerr_endline (Nodecode.Error.to_string err)
  | Ok resp ->
      let msg = (List.hd resp.choices).message in
      Option.iter (Printf.printf "Reasoning:\n%s\n\n")
        (Nodecode.Types.Message.reasoning_text msg);
      Printf.printf "Answer:\n%s\n" (Option.value ~default:"" msg.content)
```

## Streaming (SSE)

```ocaml
let req =
  Nodecode.Types.Chat_request.make
    ~messages:[ Nodecode.Types.Message.user "Audit this Dockerfile." ]
    ~max_tokens:1024 ()
in
Nodecode.Client.chat_completion_stream client req ~on_chunk:(fun chunk ->
    List.iter
      (fun (c : Nodecode.Types.chunk_choice) ->
        Option.iter print_string c.delta.content)
      chunk.choices)
```

## Models and MCP (no API key required)

`list_models`, `get_model`, `mcp_initialize`, and `mcp_list_tools` work without credentials:

```ocaml
let models = Nodecode.Client.list_models client
let init = Nodecode.Client.mcp_initialize client
let tools = Nodecode.Client.mcp_list_tools client
```

## Custom transport

Use `Nodecode.Make (My_transport)` to plug Lwt, Curl, or a mock transport into the typed protocol layer (`Nodecode.Types`, `Nodecode.Sse`, `Nodecode.Mcp`, `Nodecode.Error`).

## Docs and links

- [Nodecode](https://nodecode.ai/)
- [Cyber v1](https://nodecode.ai/cyber)
- [Cyber v1 API quickstart](https://nodecode.ai/docs/cyber)
- [Models](https://nodecode.ai/docs/models)
- [Pricing](https://nodecode.ai/docs/pricing)

## License

MIT - Copyright (c) 2026 Foresight Labs.
