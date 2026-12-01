## 0.1.0 (2026-12-01)

- Initial release of the `nodecode` OCaml SDK.
- Eio-based HTTPS client (`Cohttp_eio` + pure OCaml `Tls_eio`) and pluggable `Nodecode.Transport.S` functor (`Nodecode.Make`).
- Chat completions (`POST /v1/chat/completions`) for Cyber v1 and Decide v1, including `reasoning` / `reasoning_content` extraction, tool calling, and cached/reasoning token usage.
- Incremental Server-Sent Events parser (`Nodecode.Sse`) and streaming chat completions.
- Models catalog (`GET /v1/models`, `GET /v1/models/{id}`), account usage (`GET /v1/usage`), and image generation (`POST /v1/images/generations`).
- MCP JSON-RPC 2.0 client (`initialize`, `tools/list`, `tools/call`, `resources/list`) targeting `https://nodecode.ai/mcp`.
- Typed API errors (`402 insufficient_balance` with refill metadata, `401`, `429`).
