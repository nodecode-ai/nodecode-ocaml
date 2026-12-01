let member key = function
  | `Assoc fields -> List.assoc_opt key fields
  | _ -> None

let string_opt key json =
  match member key json with
  | Some (`String s) -> Some s
  | _ -> None

let string_or ~default key json =
  match string_opt key json with
  | Some s -> s
  | None -> default

let int_opt key json =
  match member key json with
  | Some (`Int i) -> Some i
  | Some (`Intlit s) -> int_of_string_opt s
  | _ -> None

let int_or ~default key json =
  match int_opt key json with
  | Some i -> i
  | None -> default

let int64_opt key json =
  match member key json with
  | Some (`Int i) -> Some (Int64.of_int i)
  | Some (`Intlit s) -> Int64.of_string_opt s
  | _ -> None

let int64_or ~default key json =
  match int64_opt key json with
  | Some i -> i
  | None -> default

let float_opt key json =
  match member key json with
  | Some (`Float f) -> Some f
  | Some (`Int i) -> Some (float_of_int i)
  | Some (`Intlit s) -> float_of_string_opt s
  | _ -> None

let float_or ~default key json =
  match float_opt key json with
  | Some f -> f
  | None -> default

let bool_opt key json =
  match member key json with
  | Some (`Bool b) -> Some b
  | _ -> None

let list_opt key json =
  match member key json with
  | Some (`List xs) -> Some xs
  | _ -> None

let opt_field key f = function
  | None -> []
  | Some v -> [ (key, f v) ]

let non_empty_string_field key = function
  | "" -> []
  | s -> [ (key, `String s) ]

let non_empty_list_field key f = function
  | [] -> []
  | xs -> [ (key, `List (List.map f xs)) ]

let parse_string s =
  try Ok (Yojson.Safe.from_string s)
  with Yojson.Json_error msg -> Error msg
