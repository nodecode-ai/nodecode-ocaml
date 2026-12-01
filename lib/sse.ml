type event = {
  event : string option;
  data : string;
  id : string option;
}

type parser = {
  buf : Buffer.t;
  mutable cur_event : string option;
  mutable cur_id : string option;
  mutable cur_data : string list;
}

let create () =
  { buf = Buffer.create 4096; cur_event = None; cur_id = None; cur_data = [] }

let strip_cr s =
  let n = String.length s in
  if n > 0 && s.[n - 1] = '\r' then String.sub s 0 (n - 1) else s

let emit_current p =
  match p.cur_data with
  | [] ->
      p.cur_event <- None;
      None
  | lines ->
      let ev =
        {
          event = p.cur_event;
          data = String.concat "\n" (List.rev lines);
          id = p.cur_id;
        }
      in
      p.cur_event <- None;
      p.cur_data <- [];
      Some ev

let process_line p raw_line =
  let line = strip_cr raw_line in
  if line = "" then emit_current p
  else if line.[0] = ':' then None
  else
    let field, value =
      match String.index_opt line ':' with
      | None -> (line, "")
      | Some idx ->
          let f = String.sub line 0 idx in
          let v_start =
            if idx + 1 < String.length line && line.[idx + 1] = ' ' then idx + 2
            else idx + 1
          in
          let v = String.sub line v_start (String.length line - v_start) in
          (f, v)
    in
    (match field with
    | "data" -> p.cur_data <- value :: p.cur_data
    | "event" -> p.cur_event <- Some value
    | "id" -> if not (String.contains value '\x00') then p.cur_id <- Some value
    | _ -> ());
    None

let feed p chunk =
  Buffer.add_string p.buf chunk;
  let contents = Buffer.contents p.buf in
  let len = String.length contents in
  let rec loop start acc =
    match String.index_from_opt contents start '\n' with
    | None ->
        Buffer.clear p.buf;
        if start < len then
          Buffer.add_substring p.buf contents start (len - start);
        List.rev acc
    | Some nl ->
        let line = String.sub contents start (nl - start) in
        let acc =
          match process_line p line with
          | Some ev -> ev :: acc
          | None -> acc
        in
        loop (nl + 1) acc
  in
  loop 0 []

let flush p =
  let rem = Buffer.contents p.buf in
  Buffer.clear p.buf;
  let acc =
    if rem <> "" then
      match process_line p rem with
      | Some ev -> [ ev ]
      | None -> []
    else []
  in
  match emit_current p with
  | Some ev -> List.rev (ev :: acc)
  | None -> List.rev acc

let parse_lines lines =
  let p = create () in
  let events =
    List.fold_left
      (fun acc line ->
        match process_line p line with
        | Some ev -> ev :: acc
        | None -> acc)
      [] lines
  in
  let events =
    match emit_current p with
    | Some ev -> ev :: events
    | None -> events
  in
  List.rev events

let is_done ev = String.equal (String.trim ev.data) "[DONE]"
