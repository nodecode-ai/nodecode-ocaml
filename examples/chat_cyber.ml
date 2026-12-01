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
  | Error err ->
      prerr_endline (Nodecode.Error.to_string err);
      exit 1
  | Ok resp -> (
      match resp.choices with
      | [] -> print_endline "(empty response)"
      | c :: _ ->
          (match Nodecode.Types.Message.reasoning_text c.message with
          | Some r -> Printf.printf "Reasoning:\n%s\n\n" r
          | None -> ());
          Printf.printf "Answer:\n%s\n" (Option.value ~default:"" c.message.content))
