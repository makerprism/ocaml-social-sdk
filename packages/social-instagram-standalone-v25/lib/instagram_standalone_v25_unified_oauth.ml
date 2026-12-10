module Api = Instagram_standalone_v25_api

let api = Api.Unified_login
let dialog_url = Printf.sprintf "https://www.facebook.com/%s/dialog/oauth" Api.api_version

let authorize_url ~client_id ~config_id ~redirect_uri ~state ?(force_login = false) () =
  let params =
    [ ("client_id", [ client_id ]);
      ("config_id", [ config_id ]);
      ("redirect_uri", [ redirect_uri ]);
      ("state", [ state ]);
      ("response_type", [ "code" ]);
      ("override_default_response_type", [ "true" ]) ]
    @ if force_login then [ ("prompt", [ "login" ]) ] else []
  in
  dialog_url ^ "?" ^ Uri.encoded_of_query params

type assigned_account = {
  id : string;
  username : string option;
}

type profile = {
  user_id : string;
  username : string;
  name : string option;
  profile_picture_url : string option;
  biography : string option;
}

let member name = function
  | `Assoc fields -> Option.value ~default:`Null (List.assoc_opt name fields)
  | `Null | `Bool _ | `Int _ | `Float _ | `String _ | `List _ -> `Null

let text = function
  | `String s when String.trim s <> "" -> Some s
  | `String _ | `Null | `Bool _ | `Int _ | `Float _ | `List _ | `Assoc _ -> None

let id_text = function `Int i -> Some (string_of_int i) | other -> text other

let parse body k =
  match Yojson.Basic.from_string body with
  | exception Yojson.Json_error message -> Error ("Invalid JSON: " ^ message)
  | json -> k json

let parse_token_response body =
  parse body (fun json ->
      match text (member "access_token" json) with
      | None -> Error "Token answer has no access_token"
      | Some access_token ->
          let expires_at =
            Option.bind (Social_token_expiry.expires_in_of_json json)
              (fun seconds -> Social_token_expiry.expires_at_of_expires_in seconds)
          in
          Ok
            {
              Social_core.access_token;
              refresh_token = None;
              expires_at;
              auth_type = Social_core.Bearer;
              scope = None;
            })

let parse_assigned_accounts body =
  parse body (fun json ->
      match member "data" json with
      | `List items ->
          Ok
            (List.filter_map
               (fun item ->
                 Option.map
                   (fun id -> { id; username = text (member "username" item) })
                   (id_text (member "id" item)))
               items)
      | `Null | `Bool _ | `Int _ | `Float _ | `String _ | `Assoc _ ->
          Error "assigned_instagram_accounts answer has no data list")

let parse_client_business_id body =
  parse body (fun json -> Ok (id_text (member "client_business_id" json)))

let parse_profile body =
  parse body (fun json ->
      match id_text (member "id" json), text (member "username" json) with
      | Some user_id, Some username ->
          Ok
            {
              user_id;
              username;
              name = text (member "name" json);
              profile_picture_url = text (member "profile_picture_url" json);
              biography = text (member "biography" json);
            }
      | None, _ | Some _, None -> Error "Instagram profile answer has no id or username")

let app_secret_proof ~app_secret ~access_token =
  Digestif.SHA256.(to_hex (hmac_string ~key:app_secret access_token))

let api_error (response : Social_core.response) =
  Social_meta_graph_error.to_error ~platform:Platform_types.Instagram
    ~status_code:response.status
    ~required_permissions:[ Api.permission_name api Api.Basic ]
    ~retry_after_seconds:300 response.body

let transport_error message =
  let lower = String.lowercase_ascii message in
  let sensitive =
    List.exists
      (fun needle ->
        match Str.search_forward (Str.regexp_string needle) lower 0 with
        | _ -> true
        | exception Not_found -> false)
      [ "access_token"; "client_secret"; "appsecret_proof"; "authorization" ]
  in
  Social_meta_graph_error.transport_error
    (if sensitive then "[REDACTED_SENSITIVE_TEXT]" else message)

module Make (Http : Social_core.HTTP_CLIENT) = struct
  let get_json url parse_body on_result =
    Http.get url
      (fun (response : Social_core.response) ->
        if response.status >= 200 && response.status < 300 then
          match parse_body response.body with
          | Ok value -> on_result (Ok value)
          | Error message -> on_result (Error (Error_types.Internal_error message))
        else on_result (Error (api_error response)))
      (fun err -> on_result (Error (transport_error err)))

  let exchange_code ~client_id ~client_secret ~redirect_uri ~code on_result =
    let query =
      Uri.encoded_of_query
        [ ("client_id", [ client_id ]);
          ("client_secret", [ client_secret ]);
          ("redirect_uri", [ redirect_uri ]);
          ("code", [ code ]) ]
    in
    get_json
      (Printf.sprintf "%s/oauth/access_token?%s" (Api.graph_api_base api) query)
      parse_token_response on_result

  let authed_url ~access_token ~app_secret ~path ~fields =
    let query =
      Uri.encoded_of_query
        [ ("fields", [ fields ]);
          ("access_token", [ access_token ]);
          ("appsecret_proof", [ app_secret_proof ~app_secret ~access_token ]) ]
    in
    Printf.sprintf "%s/%s?%s" (Api.graph_api_base api) path query

  let get_assigned_accounts ~access_token ~app_secret on_result =
    get_json
      (authed_url ~access_token ~app_secret ~path:"me/assigned_instagram_accounts"
         ~fields:"id,username")
      parse_assigned_accounts on_result

  let get_client_business_id ~access_token ~app_secret on_result =
    get_json
      (authed_url ~access_token ~app_secret ~path:"me" ~fields:"client_business_id")
      parse_client_business_id on_result

  let get_profile ~access_token ~app_secret ~ig_user_id on_result =
    get_json
      (authed_url ~access_token ~app_secret ~path:(Uri.pct_encode ig_user_id)
         ~fields:"id,username,name,profile_picture_url,biography")
      parse_profile on_result
end
