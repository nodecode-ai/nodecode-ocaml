type refill_info = {
  url : string;
  method_ : string;
  auth : string;
  balance_url : string option;
  coins_url : string option;
  openapi_url : string option;
  x402_topup_url : string option;
  min_usd : float option;
}

type api_error = {
  status_code : int;
  error_type : string option;
  code : string option;
  message : string option;
  param : string option;
  request_id : string option;
  refill : refill_info option;
  raw_body : string;
}

type t =
  | Api_error of api_error
  | Json_error of string
  | Transport_error of string
  | Invalid_argument of string
  | Mcp_error of { code : int; message : string; data : Yojson.Safe.t option }

let refill_of_yojson json =
  match Json_util.string_opt "url" json with
  | None -> None
  | Some url ->
      Some
        {
          url;
          method_ = Json_util.string_or ~default:"POST" "method" json;
          auth = Json_util.string_or ~default:"" "auth" json;
          balance_url = Json_util.string_opt "balance_url" json;
          coins_url = Json_util.string_opt "coins_url" json;
          openapi_url = Json_util.string_opt "openapi_url" json;
          x402_topup_url = Json_util.string_opt "x402_topup_url" json;
          min_usd = Json_util.float_opt "min_usd" json;
        }

let of_http_response ~status ?request_id ~body () =
  let base =
    {
      status_code = status;
      error_type = None;
      code = None;
      message = None;
      param = None;
      request_id;
      refill = None;
      raw_body = body;
    }
  in
  let parsed =
    match Json_util.parse_string body with
    | Error _ -> base
    | Ok json -> (
        match Json_util.member "error" json with
        | Some (`Assoc _ as err_obj) ->
            let req_id =
              match Json_util.string_opt "request_id" err_obj with
              | Some _ as id -> id
              | None -> request_id
            in
            let refill =
              match Json_util.member "refill" err_obj with
              | Some r -> refill_of_yojson r
              | None -> None
            in
            {
              base with
              error_type = Json_util.string_opt "type" err_obj;
              code = Json_util.string_opt "code" err_obj;
              message = Json_util.string_opt "message" err_obj;
              param = Json_util.string_opt "param" err_obj;
              request_id = req_id;
              refill;
            }
        | Some (`String err_str) ->
            let msg =
              match Json_util.string_opt "message" json with
              | Some m -> Some m
              | None -> Some err_str
            in
            { base with code = Some err_str; message = msg }
        | _ ->
            {
              base with
              message = Json_util.string_opt "message" json;
              code = Json_util.string_opt "code" json;
            })
  in
  Api_error parsed

let is_insufficient_balance = function
  | Api_error e ->
      e.status_code = 402
      || e.code = Some "insufficient_balance"
      || e.code = Some "topup_required"
  | _ -> false

let is_rate_limited = function
  | Api_error e -> e.status_code = 429
  | _ -> false

let is_unauthorized = function
  | Api_error e -> e.status_code = 401
  | _ -> false

let to_string = function
  | Api_error e ->
      let head =
        match e.code with
        | Some c ->
            Printf.sprintf "nodecode api error (status %d, code %s)"
              e.status_code c
        | None -> Printf.sprintf "nodecode api error (status %d)" e.status_code
      in
      let detail =
        match e.message with
        | Some m when m <> "" -> Some m
        | _ ->
            let trimmed = String.trim e.raw_body in
            if trimmed = "" then None else Some trimmed
      in
      (match detail with
      | Some d -> head ^ ": " ^ d
      | None -> head)
  | Json_error msg -> "nodecode json error: " ^ msg
  | Transport_error msg -> "nodecode transport error: " ^ msg
  | Invalid_argument msg -> "nodecode invalid argument: " ^ msg
  | Mcp_error { code; message; _ } ->
      Printf.sprintf "nodecode mcp error (%d): %s" code message

let pp fmt err = Format.pp_print_string fmt (to_string err)
