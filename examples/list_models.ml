let () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let client = Nodecode.Client.create ~sw ~net:env#net () in
  match Nodecode.Client.list_models client with
  | Error err ->
      prerr_endline (Nodecode.Error.to_string err);
      exit 1
  | Ok list ->
      List.iter
        (fun (m : Nodecode.Types.model) ->
          let ctx =
            match m.context_length with
            | Some n -> Printf.sprintf "%d ctx" n
            | None -> "n/a"
          in
          let cached =
            match m.pricing with
            | Some { cached_input_per_million = Some c; _ } ->
                Printf.sprintf "$%.3f/M cached" c
            | Some { per_image = Some p; _ } -> Printf.sprintf "$%.2f/img" p
            | _ -> "n/a"
          in
          Printf.printf "%s (%s, %s)\n" m.id ctx cached)
        list.data
