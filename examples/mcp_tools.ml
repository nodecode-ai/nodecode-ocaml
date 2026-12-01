let () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let client = Nodecode.Client.create ~sw ~net:env#net () in
  match Nodecode.Client.mcp_initialize client with
  | Error err ->
      prerr_endline (Nodecode.Error.to_string err);
      exit 1
  | Ok init -> (
      Printf.printf "MCP server: %s %s (protocol %s)\n" init.server_info.name
        init.server_info.version init.protocol_version;
      match Nodecode.Client.mcp_list_tools client with
      | Error err ->
          prerr_endline (Nodecode.Error.to_string err);
          exit 1
      | Ok tl ->
          Printf.printf "Tools (%d):\n" (List.length tl.tools);
          List.iter
            (fun (t : Nodecode.Mcp.tool_def) -> Printf.printf "  - %s\n" t.name)
            tl.tools)
