(** Reddit API v1 Provider
    
    This implementation supports posting to Reddit subreddits.
    
    Key characteristics:
    - OAuth 2.0 with Basic Auth (similar to Pinterest)
    - Access tokens expire in 1 hour
    - Refresh tokens are long-lived (use duration=permanent)
    - Posts go to subreddits, not user timelines
    - All posts require a title (max 300 chars)
    - Supports self-posts (text), link posts, images, videos, and galleries
    
    Required scopes: submit, read, mysubreddits, flair, modposts
*)

open Social_core

(** {1 Platform Constants} *)

(** Maximum title length for Reddit posts *)
let max_title_length = 300

(** Maximum body length for self-posts *)
let max_body_length = 40_000

(** Maximum image size in bytes (20MB) *)
let max_image_size_bytes = 20 * 1024 * 1024

(** Maximum video size in bytes (1GB) *)
let max_video_size_bytes = 1024 * 1024 * 1024

(** Maximum video duration in seconds (15 minutes) *)
let max_video_duration_seconds = 900

(** Maximum images in a gallery *)
let max_gallery_images = 20

(** {1 Types} *)

(** Reddit post types *)
type post_kind =
  | Self      (** Text post with title + body *)
  | Link      (** Link post with title + URL *)
  | Image     (** Image post with title + uploaded image *)
  | Video     (** Video post with title + uploaded video *)
  | Gallery   (** Gallery post with title + multiple images *)
  | Crosspost (** Crosspost from another subreddit *)

(** Subreddit information *)
type subreddit = {
  id: string;                     (** Subreddit ID (without t5_ prefix) *)
  name: string;                   (** Subreddit name (without r/ prefix) *)
  display_name: string;           (** Display name *)
  subscribers: int;               (** Number of subscribers *)
  over18: bool;                   (** Whether the subreddit is NSFW *)
  user_is_moderator: bool;        (** Whether authenticated user is a moderator *)
  submission_type: string option; (** Allowed submission type: any, link, self *)
  flair_enabled: bool;            (** Whether link flair is enabled *)
}

(** Flair information *)
type flair = {
  flair_id: string;               (** Flair template ID *)
  flair_text: string;             (** Flair text *)
  flair_text_editable: bool;      (** Whether user can edit the text *)
  flair_css_class: string option; (** CSS class for styling *)
  background_color: string option;(** Background color *)
  text_color: string option;      (** Text color: light or dark *)
}

(** Reddit user info *)
type user_info = {
  id: string;                     (** User ID (without t2_ prefix) *)
  name: string;                   (** Username *)
  icon_img: string option;        (** Profile icon URL *)
  total_karma: int;               (** Total karma *)
  created_utc: float;             (** Account creation timestamp *)
}

(** Submitted post result *)
type submitted_post = {
  id: string;                     (** Post ID (without t3_ prefix) *)
  full_id: string;                (** Full ID (t3_xxx) *)
  url: string;                    (** Reddit URL to the post *)
  subreddit: string;              (** Subreddit name *)
}

(** Gallery item for gallery posts *)
type gallery_item = {
  media_url: string;              (** URL of the image to upload *)
  caption: string option;         (** Optional caption for this image *)
  outbound_url: string option;    (** Optional outbound link for this image *)
}

(** Rate limit info parsed from Reddit response headers *)
type rate_limit_headers = {
  used: float option;             (** X-Ratelimit-Used: requests used in this period *)
  remaining: float option;        (** X-Ratelimit-Remaining: requests remaining *)
  reset: int option;              (** X-Ratelimit-Reset: seconds until period reset *)
}

(** Multi-subreddit post result *)
type multi_post_result = {
  subreddit: string;              (** Subreddit name *)
  post_id: string option;         (** Post ID if successful *)
  error: string option;           (** Error message if failed *)
}

(** Media upload result *)
type media_upload = {
  asset_id: string;               (** Asset ID from Reddit *)
  websocket_url: string option;   (** WebSocket URL for upload status (videos) *)
  upload_url: string;             (** S3 presigned URL for upload *)
  upload_fields: (string * string) list; (** S3 form fields returned by Reddit *)
}

(** {1 User-Agent} *)

(** User-Agent sent when the application configures none.

    Reddit requires every client to identify itself as
    [<platform>:<app ID>:<version> (by /u/<reddit username>)] and
    "drastically" limits generic agents
    (https://github.com/reddit-archive/reddit/wiki/API). This SDK-wide
    default identifies the library, not your app, so set your own: the
    [REDDIT_USER_AGENT] environment value for {!Make}, or [?user_agent] on
    the {!OAuth.Make} functions. *)
let default_user_agent = "ocaml:social-reddit-v1:v0.1.0"

(** Typed token-only subreddit discovery responses. *)
module Reads = Reddit_v1_reads

(** {1 OAuth Module} *)

module OAuth = struct
  (** Scope definitions for Reddit API *)
  module Scopes = struct
    (** Scopes required for posting to subreddits *)
    let posting = [
      "submit";        (* Submit posts *)
      "read";          (* Read content *)
      "mysubreddits";  (* Access moderated/subscribed subreddits *)
      "flair";         (* Set flair on posts *)
    ]
    
    (** Additional scopes for moderation *)
    let moderation = posting @ [
      "modposts";      (* Moderate posts *)
    ]
    
    (** All commonly used scopes *)
    let all = [
      "identity";
      "submit";
      "read";
      "mysubreddits";
      "flair";
      "modposts";
      "edit";
      "history";
    ]
    
    (** Operations that can be performed *)
    type operation =
      | Post_text
      | Post_link
      | Post_media
      | Post_crosspost
      | Read_subreddits
      | Manage_flair
      | Moderate
    
    (** Get scopes required for specific operations *)
    let for_operations ops =
      let needs_submit = List.exists (fun o -> 
        o = Post_text || o = Post_link || o = Post_media || o = Post_crosspost
      ) ops in
      let needs_read = List.exists (fun o -> 
        o = Read_subreddits || o = Post_crosspost
      ) ops in
      let needs_mysubreddits = List.exists (fun o -> 
        o = Read_subreddits
      ) ops in
      let needs_flair = List.exists (fun o -> o = Manage_flair) ops in
      let needs_modposts = List.exists (fun o -> o = Moderate) ops in
      (if needs_submit then ["submit"] else []) @
      (if needs_read then ["read"] else []) @
      (if needs_mysubreddits then ["mysubreddits"] else []) @
      (if needs_flair then ["flair"] else []) @
      (if needs_modposts then ["modposts"] else [])
  end
  
  (** Platform metadata for Reddit OAuth *)
  module Metadata = struct
    (** Reddit does NOT support PKCE *)
    let supports_pkce = false
    
    (** Reddit supports token refresh *)
    let supports_refresh = true
    
    (** Access tokens last 1 hour (3600 seconds) *)
    let access_token_seconds = Some 3600
    
    (** Refresh tokens are long-lived (no defined expiration) *)
    let refresh_token_seconds = None
    
    (** Recommended buffer before expiry (5 minutes) *)
    let refresh_buffer_seconds = 300
    
    (** Maximum retry attempts for token operations *)
    let max_refresh_attempts = 3
    
    (** Reddit OAuth authorization endpoint *)
    let authorization_endpoint = "https://www.reddit.com/api/v1/authorize"
    
    (** Reddit OAuth token endpoint *)
    let token_endpoint = "https://www.reddit.com/api/v1/access_token"
    
    (** Reddit API base URL (oauth.reddit.com for authenticated requests) *)
    let api_base = "https://oauth.reddit.com"
    
    (** Reddit public API base URL *)
    let public_api_base = "https://www.reddit.com"
  end
  
  (** Generate authorization URL for Reddit OAuth 2.0 flow
      
      @param client_id Reddit App ID
      @param redirect_uri Registered callback URL
      @param state CSRF protection state parameter
      @param scopes OAuth scopes to request (defaults to Scopes.posting)
      @param duration Token duration: "temporary" or "permanent" (for refresh tokens)
      @return Full authorization URL to redirect user to
  *)
  let get_authorization_url ~client_id ~redirect_uri ~state 
      ?(scopes=Scopes.posting) ?(duration="permanent") () =
    let scope_str = String.concat " " scopes in
    let params = [
      ("client_id", client_id);
      ("redirect_uri", redirect_uri);
      ("state", state);
      ("scope", scope_str);
      ("response_type", "code");
      ("duration", duration);
    ] in
    let query = List.map (fun (k, v) -> 
      Printf.sprintf "%s=%s" k (Uri.pct_encode v)
    ) params |> String.concat "&" in
    Printf.sprintf "%s?%s" Metadata.authorization_endpoint query
  
  (** Parses a [/api/v1/me] body into {!user_info}. Missing karma or
      creation time read as [0]. [Error] without [id] and [name]. *)
  let parse_me body : (user_info, string) Stdlib.result =
    match Yojson.Basic.from_string body with
    | exception Yojson.Json_error message -> Stdlib.Error ("/api/v1/me response is not JSON: " ^ message)
    | `Assoc fields -> (
        let text key =
          match List.assoc_opt key fields with
          | Some (`String value) when value <> "" -> Some value
          | Some (`String _ | `Null | `Bool _ | `Int _ | `Float _ | `List _ | `Assoc _) | None -> None
        in
        match text "id", text "name" with
        | Some id, Some name ->
            Stdlib.Ok
              { id;
                name;
                icon_img = text "icon_img";
                total_karma =
                  (match List.assoc_opt "total_karma" fields with
                   | Some (`Int karma) -> karma
                   | Some (`Float karma) -> int_of_float karma
                   | Some (`Null | `Bool _ | `String _ | `List _ | `Assoc _) | None -> 0);
                created_utc =
                  (match List.assoc_opt "created_utc" fields with
                   | Some (`Float created) -> created
                   | Some (`Int created) -> float_of_int created
                   | Some (`Null | `Bool _ | `String _ | `List _ | `Assoc _) | None -> 0.0) }
        | (Some _ | None), _ -> Stdlib.Error "/api/v1/me response has no id or name")
    | `Null | `Bool _ | `Int _ | `Float _ | `String _ | `List _ ->
        Stdlib.Error "/api/v1/me response is not an object"

  (** The SDK error for a failed identity read. *)
  let me_error ~status_code ~headers body =
    match status_code with
    | 401 -> Error_types.Auth_error Error_types.Token_invalid
    | 403 ->
        Error_types.Auth_error
          (Error_types.Insufficient_permissions { required = [ "identity" ];
            platform_message = (Social_provider_error_detail.of_response ~status_code body).message })
    | 429 ->
        let retry_after_seconds =
          List.find_map
            (fun (key, value) ->
              if String.lowercase_ascii key = "x-ratelimit-reset" then
                Option.map int_of_float (float_of_string_opt (String.trim value))
              else None)
            headers
        in
        Error_types.make_rate_limited ?retry_after_seconds ~remaining:0 ()
    | _ ->
        Error_types.make_api_error ~platform:Platform_types.Reddit ~status_code
          ~message:(Printf.sprintf "Reddit /api/v1/me failed (%d)" status_code) ~raw_response:body ()

  (** OAuth operations requiring HTTP client *)
  module Make (Http : HTTP_CLIENT) = struct
    (** Helper to create Basic Auth header
        Reddit requires credentials in Basic Auth format for token operations.
    *)
    let make_basic_auth ~client_id ~client_secret =
      let auth_string = String.trim client_id ^ ":" ^ String.trim client_secret in
      "Basic " ^ Base64.encode_exn auth_string
    
    (** Exchange authorization code for access token
        
        Note: Reddit uses Basic Authentication - client credentials go
        in the Authorization header, not in the request body.
        
        @param client_id Reddit App ID
        @param client_secret Reddit App Secret
        @param redirect_uri Registered callback URL
        @param code Authorization code from callback
        @param on_success Continuation receiving credentials
        @param on_error Continuation receiving error message
    *)
    let exchange_code ?(user_agent = default_user_agent) ~client_id ~client_secret ~redirect_uri ~code on_success on_error =
      let body = Social_core.form_urlencode_kvs [
        ("grant_type", "authorization_code");
        ("code", code);
        ("redirect_uri", redirect_uri);
      ] in
      let headers = [
        ("Content-Type", "application/x-www-form-urlencoded");
        ("Authorization", make_basic_auth ~client_id ~client_secret);
        ("User-Agent", user_agent);
      ] in
      
      Http.post ~headers ~body Metadata.token_endpoint
        (fun response ->
          if response.status >= 200 && response.status < 300 then
            try
              let json = Yojson.Basic.from_string response.body in
              let open Yojson.Basic.Util in
              let access_token = json |> member "access_token" |> to_string in
              let refresh_token = 
                try Some (json |> member "refresh_token" |> to_string)
                with _ -> None in
              let expires_in = 
                try json |> member "expires_in" |> to_int
                with _ -> 3600 (* Default to 1 hour *)
              in
              let expires_at = 
                let now = Ptime_clock.now () in
                match Ptime.add_span now (Ptime.Span.of_int_s expires_in) with
                | Some exp -> Some (Ptime.to_rfc3339 exp)
                | None -> None in
              let token_type_str =
                try json |> member "token_type" |> to_string
                with _ -> "Bearer" in
              let scope =
                try Some (json |> member "scope" |> to_string)
                with _ -> None in
              let creds : credentials = {
                access_token;
                refresh_token;
                expires_at;
                auth_type = auth_type_of_string token_type_str;
                scope;
              } in
              on_success creds
            with e ->
              on_error (Printf.sprintf "Failed to parse token response: %s" (Printexc.to_string e))
          else
            on_error (Printf.sprintf "Token exchange failed (%d): %s" response.status response.body))
        on_error

    (** Refresh access token
        
        Reddit access tokens last 1 hour. Refresh tokens last indefinitely
        as long as they're used within 1 year.
        
        @param client_id Reddit App ID
        @param client_secret Reddit App Secret
        @param refresh_token The refresh token from initial auth
        @param on_success Continuation receiving refreshed credentials
        @param on_error Continuation receiving error message
    *)
    let refresh_token ?(user_agent = default_user_agent) ~client_id ~client_secret ~refresh_token on_success on_error =
      let body = Social_core.form_urlencode_kvs [
        ("grant_type", "refresh_token");
        ("refresh_token", refresh_token);
      ] in
      let headers = [
        ("Content-Type", "application/x-www-form-urlencoded");
        ("Authorization", make_basic_auth ~client_id ~client_secret);
        ("User-Agent", user_agent);
      ] in
      
      Http.post ~headers ~body Metadata.token_endpoint
        (fun response ->
          if response.status >= 200 && response.status < 300 then
            try
              let json = Yojson.Basic.from_string response.body in
              let open Yojson.Basic.Util in
              let access_token = json |> member "access_token" |> to_string in
              let new_refresh_token = 
                try Some (json |> member "refresh_token" |> to_string)
                with _ -> Some refresh_token in  (* Keep old if not returned *)
              let expires_in = 
                try json |> member "expires_in" |> to_int
                with _ -> 3600
              in
              let expires_at = 
                let now = Ptime_clock.now () in
                match Ptime.add_span now (Ptime.Span.of_int_s expires_in) with
                | Some exp -> Some (Ptime.to_rfc3339 exp)
                | None -> None in
              let token_type_str =
                try json |> member "token_type" |> to_string
                with _ -> "Bearer" in
              let scope =
                try Some (json |> member "scope" |> to_string)
                with _ -> None in
              let creds : credentials = {
                access_token;
                refresh_token = new_refresh_token;
                expires_at;
                auth_type = auth_type_of_string token_type_str;
                scope;
              } in
              on_success creds
            with e ->
              on_error (Printf.sprintf "Failed to parse refresh response: %s" (Printexc.to_string e))
          else
            on_error (Printf.sprintf "Token refresh failed (%d): %s" response.status response.body))
        on_error
    
    (** Get user account info using access token
        
        @param access_token Valid access token
        @param on_success Continuation receiving user info
        @param on_error Continuation receiving error message
    *)
    let get_user_info ?(user_agent = default_user_agent) ~access_token on_success on_error =
      let url = Metadata.api_base ^ "/api/v1/me" in
      let headers = [
        ("Authorization", "Bearer " ^ access_token);
        ("User-Agent", user_agent);
      ] in
      
      Http.get ~headers url
        (fun response ->
          if response.status >= 200 && response.status < 300 then
            try
              let open Yojson.Basic.Util in
              let json = Yojson.Basic.from_string response.body in
              let user : user_info = {
                id = json |> member "id" |> to_string;
                name = json |> member "name" |> to_string;
                icon_img = (try Some (json |> member "icon_img" |> to_string) with _ -> None);
                total_karma = (try json |> member "total_karma" |> to_int with _ -> 0);
                created_utc = (try json |> member "created_utc" |> to_float with _ -> 0.0);
              } in
              on_success user
            with e ->
              on_error (Printf.sprintf "Failed to parse user info: %s" (Printexc.to_string e))
          else
            on_error (Printf.sprintf "Get user info failed (%d): %s" response.status response.body))
        on_error
    
    (** {!get_user_info} with typed errors, as [user_info Error_types.api_result]:
        [GET https://oauth.reddit.com/api/v1/me]
        ({{:https://www.reddit.com/dev/api/#GET_api_v1_me}}, scope
        [identity]), before any account is stored. 401 is [Token_invalid],
        403 [Insufficient_permissions ["identity"]], 429 [Rate_limited] (with
        [x-ratelimit-reset] when sent), otherwise [Api_error] with the body;
        a body without [id] and [name] is [Internal_error].

        @param user_agent Reddit requires a unique, descriptive User-Agent
          per app ({!default_user_agent} otherwise). *)
    let get_me ?(user_agent = default_user_agent) ~access_token on_result =
      let headers = [ ("Authorization", "Bearer " ^ access_token); ("User-Agent", user_agent) ] in
      Http.get ~headers (Metadata.api_base ^ "/api/v1/me")
        (fun response ->
          if response.status >= 200 && response.status < 300 then
            match parse_me response.body with
            | Stdlib.Ok user -> on_result (Stdlib.Ok user)
            | Stdlib.Error message -> on_result (Stdlib.Error (Error_types.Internal_error message))
          else
            on_result (Stdlib.Error (me_error ~status_code:response.status ~headers:response.headers response.body)))
        (fun err -> on_result (Stdlib.Error (Error_types.Network_error (Error_types.Connection_failed err))))

    (** Revoke access token
        
        @param client_id Reddit App ID
        @param client_secret Reddit App Secret
        @param token The token to revoke (access or refresh)
        @param token_type_hint "access_token" or "refresh_token"
        @param on_success Continuation called on successful revocation
        @param on_error Continuation receiving error message
    *)
    let revoke_token ?(user_agent = default_user_agent) ~client_id ~client_secret ~token ?(token_type_hint="access_token") on_success on_error =
      let url = "https://www.reddit.com/api/v1/revoke_token" in
      let body = Social_core.form_urlencode_kvs [
        ("token", token);
        ("token_type_hint", token_type_hint);
      ] in
      let headers = [
        ("Content-Type", "application/x-www-form-urlencoded");
        ("Authorization", make_basic_auth ~client_id ~client_secret);
        ("User-Agent", user_agent);
      ] in
      
      Http.post ~headers ~body url
        (fun response ->
          (* Reddit returns 204 No Content on success *)
          if response.status >= 200 && response.status < 300 then
            on_success ()
          else
            on_error (Printf.sprintf "Token revocation failed (%d): %s" response.status response.body))
        on_error
  end
end

(** {1 Configuration Interface} *)

module type CONFIG = sig
  module Http : HTTP_CLIENT
  
  val get_env : string -> string option
  val get_credentials : account_id:string -> (credentials -> unit) -> (string -> unit) -> unit
  val update_credentials : account_id:string -> credentials:credentials -> (unit -> unit) -> (string -> unit) -> unit
  val update_health_status : account_id:string -> status:string -> error_message:string option -> (unit -> unit) -> (string -> unit) -> unit
end

(** {1 Main Provider Functor} *)

module type COORDINATED_CONFIG = sig
  include CONFIG

  val with_refresh_lock :
    account_id:string ->
    ((Social_core.credentials -> unit) -> (Error_types.error -> unit) -> unit) ->
    (Social_core.credentials -> unit) ->
    (Error_types.error -> unit) -> unit
end

module Make_coordinated (Config : COORDINATED_CONFIG) = struct
  let api_base = "https://oauth.reddit.com"
  
  (** The library default, kept for compatibility. Requests send
      {!request_user_agent}[ ()] instead. *)
  let user_agent = default_user_agent

  (** The [User-Agent] for every request: [REDDIT_USER_AGENT] from
      [Config.get_env] when set and non-blank, otherwise
      {!default_user_agent}. Read per request, like the other [REDDIT_*]
      settings. *)
  let request_user_agent () =
    match Config.get_env "REDDIT_USER_AGENT" with
    | Some value when String.trim value <> "" -> String.trim value
    | Some _ | None -> default_user_agent
  
  (** {1 Validation Functions} *)
  
  (** Validate a post title *)
  let validate_title title =
    let errors = ref [] in
    let len = String.length title in
    if len = 0 then
      errors := Error_types.Text_empty :: !errors
    else if len > max_title_length then
      errors := Error_types.Text_too_long { length = len; max = max_title_length } :: !errors;
    if !errors = [] then Ok ()
    else Error (List.rev !errors)
  
  (** Validate a post body (for self-posts) *)
  let validate_body body =
    let errors = ref [] in
    let len = String.length body in
    if len > max_body_length then
      errors := Error_types.Text_too_long { length = len; max = max_body_length } :: !errors;
    if !errors = [] then Ok ()
    else Error (List.rev !errors)
  
  (** Validate a complete post *)
  let validate_post ~title ?body ?url ?(media_count=0) () =
    let errors = ref [] in
    
    (* Title is always required *)
    (match validate_title title with
     | Error errs -> errors := !errors @ errs
     | Ok () -> ());
    
    (* Body validation for self-posts *)
    (match body with
     | Some b -> 
         (match validate_body b with
          | Error errs -> errors := !errors @ errs
          | Ok () -> ())
     | None -> ());
    
    (* URL validation for link posts *)
    (match url with
     | Some u when String.length u > 0 ->
         (* Basic URL validation *)
         if not (String.sub u 0 (min 4 (String.length u)) = "http") then
           errors := Error_types.Invalid_url u :: !errors
     | _ -> ());
    
    (* Gallery validation *)
    if media_count > max_gallery_images then
      errors := Error_types.Too_many_media { count = media_count; max = max_gallery_images } :: !errors;
    
    if !errors = [] then Ok ()
    else Error (List.rev !errors)
  
  (** Validate media file for Reddit *)
  let validate_media ~(media : Platform_types.post_media) =
    match media.Platform_types.media_type with
    | Platform_types.Image ->
        if media.file_size_bytes > max_image_size_bytes then
          Error [Error_types.Media_too_large { 
            size_bytes = media.file_size_bytes; 
            max_bytes = max_image_size_bytes 
          }]
        else
          Ok ()
    | Platform_types.Video ->
        if media.file_size_bytes > max_video_size_bytes then
          Error [Error_types.Media_too_large { 
            size_bytes = media.file_size_bytes; 
            max_bytes = max_video_size_bytes 
          }]
        else
          (match media.duration_seconds with
           | Some d when d > float_of_int max_video_duration_seconds ->
               Error [Error_types.Video_too_long { 
                 duration_seconds = d; 
                 max_seconds = max_video_duration_seconds 
               }]
           | _ -> Ok ())
    | Platform_types.Gif ->
        if media.file_size_bytes > max_image_size_bytes then
          Error [Error_types.Media_too_large { 
            size_bytes = media.file_size_bytes; 
            max_bytes = max_image_size_bytes 
          }]
        else
          Ok ()
  
  (** {1 Error Handling} *)
  
  (** Parse Reddit API error response *)
  let parse_api_error ~status_code ~response_body =
    try
      let json = Yojson.Basic.from_string response_body in
      let open Yojson.Basic.Util in
      
      (* Check for JSON errors format *)
      let json_errors = 
        try json |> member "json" |> member "errors" |> to_list
        with _ -> []
      in
      
      if List.length json_errors > 0 then
        let first_error = List.hd json_errors |> to_list in
        let error_code = List.nth first_error 0 |> to_string in
        let error_msg = List.nth first_error 1 |> to_string in
        
        (* Map Reddit error codes to SDK error types *)
        match error_code with
        | "RATELIMIT" ->
            (* Parse "try again in X minutes/seconds" - handles both singular and plural *)
            let retry_after = 
              if String.length error_msg > 0 then
                try 
                  let regex = Str.regexp {|in \([0-9]+\) \(minute\|second\|millisecond\)|} in
                  let _ = Str.search_forward regex error_msg 0 in
                  let num = int_of_string (Str.matched_group 1 error_msg) in
                  let unit_str = Str.matched_group 2 error_msg in
                  Some (if unit_str = "minute" then num * 60 
                        else if unit_str = "millisecond" then 1  (* round up to 1 second *)
                        else num)
                with Not_found -> None
                   | _ -> None
              else None
            in
            Error_types.Rate_limited { 
              retry_after_seconds = retry_after;
              limit = None;
              remaining = Some 0;
              reset_at = None;
            }
        | "USER_REQUIRED" | "INVALID_TOKEN" ->
            Error_types.Auth_error Error_types.Token_invalid
        | "SUBREDDIT_NOTALLOWED" | "SUBREDDIT_NOEXIST" ->
            Error_types.Auth_error (Error_types.Insufficient_permissions {
              required = ["subreddit_access"];
              platform_message = Some error_msg;
            })
        | "NO_SELFS" ->
            Error_types.Api_error {
              status_code;
              message = "This subreddit doesn't allow text posts";
              platform = Platform_types.Reddit;
              raw_response = Some response_body;
              request_id = None;
            }
        | "NO_LINKS" ->
            Error_types.Api_error {
              status_code;
              message = "This subreddit doesn't allow link posts";
              platform = Platform_types.Reddit;
              raw_response = Some response_body;
              request_id = None;
            }
        | "BAD_SR_NAME" ->
            Error_types.Resource_not_found ("subreddit: " ^ error_msg)
        | "ALREADY_SUB" ->
            Error_types.Duplicate_content
        | _ ->
            Error_types.Api_error {
              status_code;
              message = error_msg;
              platform = Platform_types.Reddit;
              raw_response = Some response_body;
              request_id = None;
            }
      else
        (* Check for simple error format *)
        let error_msg = 
          try json |> member "message" |> to_string
          with _ -> 
            try json |> member "error" |> to_string
            with _ -> response_body
        in
        
        if status_code = 401 then
          Error_types.Auth_error Error_types.Token_invalid
        else if status_code = 403 then
          Error_types.Auth_error (Error_types.Insufficient_permissions {
            required = [];
            platform_message = Some error_msg;
          })
        else if status_code = 429 then
          Error_types.Rate_limited { 
            retry_after_seconds = Some 60;
            limit = None;
            remaining = Some 0;
            reset_at = None;
          }
        else
          Error_types.Api_error {
            status_code;
            message = error_msg;
            platform = Platform_types.Reddit;
            raw_response = Some response_body;
            request_id = None;
          }
    with _ ->
      Error_types.Api_error {
        status_code;
        message = response_body;
        platform = Platform_types.Reddit;
        raw_response = Some response_body;
        request_id = None;
      }
  
  let get_token_json ~access_token ~path ~query ~parse on_result =
    let url =
      Uri.with_query (Uri.of_string (api_base ^ path)) query |> Uri.to_string
    in
    let headers =
      [
        ("Authorization", "Bearer " ^ access_token);
        ("User-Agent", request_user_agent ());
      ]
    in
    Config.Http.get ~headers url
      (fun response ->
        if response.status >= 200 && response.status < 300 then
          let result =
            try parse (Yojson.Basic.from_string response.body)
            with Yojson.Json_error _ -> Stdlib.Error "Invalid JSON response"
          in
          on_result
            (Result.map_error
               (fun message ->
                 Error_types.Internal_error
                   ("Failed to parse Reddit response: " ^ message))
               result)
        else
          on_result
            (Stdlib.Error
               (parse_api_error ~status_code:response.status
                  ~response_body:response.body)))
      (fun _ ->
        on_result
          (Stdlib.Error
             (Error_types.Network_error
                (Error_types.Connection_failed "Reddit request failed"))))

  (** Token-only moderator Listing. See {!Reads} for scopes and paging. *)
  let get_moderated_subreddits_with_token ~access_token ?after ?(limit = 100)
      on_result =
    let query =
      [ ("limit", [ string_of_int (max 1 (min 100 limit)) ]) ]
      @ match after with None -> [] | Some cursor -> [ ("after", [ cursor ]) ]
    in
    get_token_json ~access_token ~path:"/subreddits/mine/moderator" ~query
      ~parse:Reads.page_of_json on_result

  let with_subreddit subreddit on_result request =
    if String.trim subreddit = "" then
      on_result
        (Stdlib.Error
           (Error_types.Validation_error
              [ Error_types.Invalid_url "subreddit must not be empty" ]))
    else request (Uri.pct_encode (String.trim subreddit))

  (** Token-only flair templates. See {!Reads} for the response contract. *)
  let get_subreddit_flairs_with_token ~access_token ~subreddit on_result =
    with_subreddit subreddit on_result (fun name ->
        get_token_json ~access_token
          ~path:("/r/" ^ name ^ "/api/link_flair_v2")
          ~query:[] ~parse:Reads.flairs_of_json on_result)

  (** Token-only subreddit details, including moderator status. See {!Reads}. *)
  let get_subreddit_about_with_token ~access_token ~subreddit on_result =
    with_subreddit subreddit on_result (fun name ->
        get_token_json ~access_token
          ~path:("/r/" ^ name ^ "/about")
          ~query:[] ~parse:Reads.about_of_json on_result)

  (** {1 Token Management} *)
  
  (** Check if token needs refresh *)
  let token_needs_refresh creds =
    match creds.expires_at with
    | None -> false  (* No expiry info, assume valid *)
    | Some expires_at_str ->
        try
          match Ptime.of_rfc3339 expires_at_str with
          | Ok (exp_time, _, _) ->
              let now = Ptime_clock.now () in
              let buffer = Ptime.Span.of_int_s OAuth.Metadata.refresh_buffer_seconds in
              (match Ptime.sub_span exp_time buffer with
               | Some threshold -> Ptime.is_earlier now ~than:threshold |> not
               | None -> true)
          | Error _ -> false
        with _ -> false
  
  (** Ensure we have a valid access token, refreshing if necessary *)
  let acquire_credentials ~with_refresh_lock ~reused ~renewed ~account_id on_success on_error =
    let load_credentials ~account_id on_loaded on_load_error =
      Config.get_credentials ~account_id
        (fun creds ->
          let expires_at =
            match creds.Social_core.expires_at with
            | Some expires_at ->
                (match Ptime.of_rfc3339 expires_at with
                 | Ok _ -> Some expires_at
                 | Error _ -> None)
            | None -> None
          in
          on_loaded { creds with Social_core.expires_at = expires_at })
        on_load_error
    in
    let perform_refresh ~credentials on_refresh_success on_refresh_error =
      match credentials.Social_core.refresh_token with
      | None -> on_refresh_error (Error_types.Auth_error Error_types.Token_expired)
      | Some refresh_token ->
          let client_id = Config.get_env "REDDIT_CLIENT_ID" |> Option.value ~default:"" in
          let client_secret = Config.get_env "REDDIT_CLIENT_SECRET" |> Option.value ~default:"" in
          if client_id = "" || client_secret = "" then
            on_refresh_error (Error_types.Auth_error Error_types.Missing_credentials)
          else
            let module OAuthHttp = OAuth.Make(Config.Http) in
            OAuthHttp.refresh_token ~user_agent:(request_user_agent ())
              ~client_id ~client_secret ~refresh_token
              on_refresh_success
              (fun err -> on_refresh_error (Error_types.Auth_error (Error_types.Refresh_failed err)))
    in
    let update_health ~account_id ~status ~error_message on_health_ok _on_health_error =
      Config.update_health_status ~account_id ~status ~error_message on_health_ok
        (fun _ -> on_health_ok ())
    in
    Social_refresh.Orchestrator.ensure_with_result ~reused ~renewed
      ~with_refresh_lock
      ~reload_credentials:load_credentials
      ~policy:{ Social_refresh.refresh_window_seconds = OAuth.Metadata.refresh_buffer_seconds }
      ~map_load_error:(fun err -> Error_types.Auth_error (Error_types.Refresh_failed err))
      ~map_persist_error:(fun err -> Error_types.Auth_error (Error_types.Refresh_failed err))
      ~account_id
      ~load_credentials
      ~perform_refresh
      ~persist_credentials:Config.update_credentials
      ~update_health
      on_success on_error

  let ensure_valid_token ~account_id on_success on_error =
    acquire_credentials ~with_refresh_lock:Config.with_refresh_lock
      ~reused:Fun.id ~renewed:Fun.id ~account_id
      (fun credentials -> on_success credentials.Social_core.access_token) on_error

  let ensure_valid_token_with_outcome ~with_refresh_lock ~account_id on_success on_error =
    acquire_credentials ~with_refresh_lock
      ~reused:(fun credentials -> Social_credential_outcome.Reused credentials.Social_core.access_token)
      ~renewed:(fun credentials -> Social_credential_outcome.Renewed credentials.Social_core.access_token)
      ~account_id on_success on_error
  
  (** {1 API Functions} *)
  
  (** Get moderated subreddits for the authenticated user *)
  let get_moderated_subreddits ~account_id on_result =
    ensure_valid_token ~account_id
      (fun access_token ->
        let url = api_base ^ "/subreddits/mine/moderator?limit=100" in
        let headers = [
          ("Authorization", "Bearer " ^ access_token);
          ("User-Agent", request_user_agent ());
        ] in
        
        Config.Http.get ~headers url
          (fun response ->
            if response.status >= 200 && response.status < 300 then
              try
                let open Yojson.Basic.Util in
                let json = Yojson.Basic.from_string response.body in
                let children = json |> member "data" |> member "children" |> to_list in
                let subreddits = List.map (fun child ->
                  let data = child |> member "data" in
                  {
                    id = data |> member "id" |> to_string;
                    name = data |> member "display_name" |> to_string;
                    display_name = data |> member "display_name" |> to_string;
                    subscribers = (try data |> member "subscribers" |> to_int with _ -> 0);
                    over18 = (try data |> member "over18" |> to_bool with _ -> false);
                    user_is_moderator = true;
                    submission_type = (try Some (data |> member "submission_type" |> to_string) with _ -> None);
                    flair_enabled = (try data |> member "link_flair_enabled" |> to_bool with _ -> false);
                  }
                ) children in
                on_result (Error_types.Success subreddits)
              with e ->
                on_result (Error_types.Failure (Error_types.Internal_error (Printf.sprintf "Failed to parse subreddits: %s" (Printexc.to_string e))))
            else
              on_result (Error_types.Failure (parse_api_error ~status_code:response.status ~response_body:response.body)))
          (fun err -> on_result (Error_types.Failure (Error_types.Internal_error err))))
      (fun err -> on_result (Error_types.Failure err))
  
  (** Get available flairs for a subreddit *)
  let get_subreddit_flairs ~account_id ~subreddit on_result =
    ensure_valid_token ~account_id
      (fun access_token ->
        let url = Printf.sprintf "%s/r/%s/api/link_flair_v2" api_base subreddit in
        let headers = [
          ("Authorization", "Bearer " ^ access_token);
          ("User-Agent", request_user_agent ());
        ] in
        
        Config.Http.get ~headers url
          (fun response ->
            if response.status >= 200 && response.status < 300 then
              try
                let open Yojson.Basic.Util in
                let json = Yojson.Basic.from_string response.body in
                let flair_list = to_list json in
                let flairs = List.map (fun f ->
                  {
                    flair_id = f |> member "id" |> to_string;
                    flair_text = (try f |> member "text" |> to_string with _ -> "");
                    flair_text_editable = (try f |> member "text_editable" |> to_bool with _ -> false);
                    flair_css_class = (try Some (f |> member "css_class" |> to_string) with _ -> None);
                    background_color = (try Some (f |> member "background_color" |> to_string) with _ -> None);
                    text_color = (try Some (f |> member "text_color" |> to_string) with _ -> None);
                  }
                ) flair_list in
                on_result (Error_types.Success flairs)
              with e ->
                on_result (Error_types.Failure (Error_types.Internal_error (Printf.sprintf "Failed to parse flairs: %s" (Printexc.to_string e))))
            else
              on_result (Error_types.Failure (parse_api_error ~status_code:response.status ~response_body:response.body)))
          (fun err -> on_result (Error_types.Failure (Error_types.Internal_error err))))
      (fun err -> on_result (Error_types.Failure err))

  (** Check if a subreddit requires flair for posts *)
  let check_flair_required ~account_id ~subreddit on_result =
    ensure_valid_token ~account_id
      (fun access_token ->
        let url = Printf.sprintf "%s/api/v1/%s/post_requirements" api_base subreddit in
        let headers = [
          ("Authorization", "Bearer " ^ access_token);
          ("User-Agent", request_user_agent ());
        ] in
        
        Config.Http.get ~headers url
          (fun response ->
            if response.status >= 200 && response.status < 300 then
              try
                let open Yojson.Basic.Util in
                let json = Yojson.Basic.from_string response.body in
                let flair_required = 
                  try json |> member "is_flair_required" |> to_bool
                  with _ -> false
                in
                on_result (Error_types.Success flair_required)
              with e ->
                on_result (Error_types.Failure (Error_types.Internal_error (Printf.sprintf "Failed to parse post requirements: %s" (Printexc.to_string e))))
            else if response.status = 404 then
              (* Post requirements endpoint may not exist for all subreddits *)
              on_result (Error_types.Success false)
            else
              on_result (Error_types.Failure (parse_api_error ~status_code:response.status ~response_body:response.body)))
          (fun err -> on_result (Error_types.Failure (Error_types.Internal_error err))))
      (fun err -> on_result (Error_types.Failure err))
  
  (** Submit a self-post (text post) to a subreddit *)
  let submit_self_post ~account_id ~subreddit ~title ?body 
      ?flair_id ?flair_text ?(nsfw=false) ?(spoiler=false) () on_result =
    (* Validate *)
    match validate_post ~title ?body () with
    | Error errs -> on_result (Error_types.Failure (Error_types.Validation_error errs))
    | Ok () ->
        ensure_valid_token ~account_id
          (fun access_token ->
            let url = api_base ^ "/api/submit" in
            
            (* Build form data *)
            let form_params = [
              ("api_type", "json");
              ("kind", "self");
              ("sr", subreddit);
              ("title", title);
              ("text", Option.value ~default:"" body);
              ("nsfw", string_of_bool nsfw);
              ("spoiler", string_of_bool spoiler);
            ] in
            
            (* Add optional flair *)
            let form_params = match flair_id with
              | Some id -> ("flair_id", id) :: form_params
              | None -> form_params
            in
            let form_params = match flair_text with
              | Some text -> ("flair_text", text) :: form_params
              | None -> form_params
            in
            
            let body = Social_core.form_urlencode_kvs form_params in
            
            let headers = [
              ("Authorization", "Bearer " ^ access_token);
              ("User-Agent", request_user_agent ());
              ("Content-Type", "application/x-www-form-urlencoded");
            ] in
            
            Config.Http.post ~headers ~body url
              (fun response ->
                if response.status >= 200 && response.status < 300 then
                  try
                    let open Yojson.Basic.Util in
                    let json = Yojson.Basic.from_string response.body in
                    
                    (* Check for errors in the JSON response *)
                    let errors = 
                      try json |> member "json" |> member "errors" |> to_list
                      with _ -> []
                    in
                    
                    if List.length errors > 0 then
                      on_result (Error_types.Failure (parse_api_error ~status_code:200 ~response_body:response.body))
                    else
                      let data = json |> member "json" |> member "data" in
                      let post : submitted_post = {
                        id = data |> member "id" |> to_string;
                        full_id = data |> member "name" |> to_string;
                        url = data |> member "url" |> to_string;
                        subreddit;
                      } in
                      on_result (Error_types.Success post.id)
                  with e ->
                    on_result (Error_types.Failure (Error_types.Internal_error (Printf.sprintf "Failed to parse response: %s" (Printexc.to_string e))))
                else
                  on_result (Error_types.Failure (parse_api_error ~status_code:response.status ~response_body:response.body)))
              (fun err -> on_result (Error_types.Failure (Error_types.Internal_error err))))
          (fun err -> on_result (Error_types.Failure err))
  
  (** Submit a link post to a subreddit *)
  let submit_link_post ~account_id ~subreddit ~title ~url:link_url 
      ?flair_id ?flair_text ?(nsfw=false) ?(spoiler=false) ?(resubmit=false) () on_result =
    (* Validate *)
    match validate_post ~title ~url:link_url () with
    | Error errs -> on_result (Error_types.Failure (Error_types.Validation_error errs))
    | Ok () ->
        ensure_valid_token ~account_id
          (fun access_token ->
            let api_url = api_base ^ "/api/submit" in
            
            (* Build form data *)
            let form_params = [
              ("api_type", "json");
              ("kind", "link");
              ("sr", subreddit);
              ("title", title);
              ("url", link_url);
              ("nsfw", string_of_bool nsfw);
              ("spoiler", string_of_bool spoiler);
              ("resubmit", string_of_bool resubmit);
            ] in
            
            (* Add optional flair *)
            let form_params = match flair_id with
              | Some id -> ("flair_id", id) :: form_params
              | None -> form_params
            in
            let form_params = match flair_text with
              | Some text -> ("flair_text", text) :: form_params
              | None -> form_params
            in
            
            let body = Social_core.form_urlencode_kvs form_params in
            
            let headers = [
              ("Authorization", "Bearer " ^ access_token);
              ("User-Agent", request_user_agent ());
              ("Content-Type", "application/x-www-form-urlencoded");
            ] in
            
            Config.Http.post ~headers ~body api_url
              (fun response ->
                if response.status >= 200 && response.status < 300 then
                  try
                    let open Yojson.Basic.Util in
                    let json = Yojson.Basic.from_string response.body in
                    
                    let errors = 
                      try json |> member "json" |> member "errors" |> to_list
                      with _ -> []
                    in
                    
                    if List.length errors > 0 then
                      on_result (Error_types.Failure (parse_api_error ~status_code:200 ~response_body:response.body))
                    else
                      let data = json |> member "json" |> member "data" in
                      let post : submitted_post = {
                        id = data |> member "id" |> to_string;
                        full_id = data |> member "name" |> to_string;
                        url = data |> member "url" |> to_string;
                        subreddit;
                      } in
                      on_result (Error_types.Success post.id)
                  with e ->
                    on_result (Error_types.Failure (Error_types.Internal_error (Printf.sprintf "Failed to parse response: %s" (Printexc.to_string e))))
                else
                  on_result (Error_types.Failure (parse_api_error ~status_code:response.status ~response_body:response.body)))
              (fun err -> on_result (Error_types.Failure (Error_types.Internal_error err))))
          (fun err -> on_result (Error_types.Failure err))
  
  (** Get media upload lease from Reddit (for image/video posts) *)
  let get_media_upload_lease ~account_id ~filename ~mimetype on_result =
    ensure_valid_token ~account_id
      (fun access_token ->
        let url = api_base ^ "/api/media/asset.json" in
        
        let form_params = [
          ("filepath", filename);
          ("mimetype", mimetype);
        ] in
        
        let body = Social_core.form_urlencode_kvs form_params in

        let headers = [
          ("Authorization", "Bearer " ^ access_token);
          ("User-Agent", request_user_agent ());
          ("Content-Type", "application/x-www-form-urlencoded");
        ] in
        
        Config.Http.post ~headers ~body url
          (fun response ->
            if response.status >= 200 && response.status < 300 then
              try
                let open Yojson.Basic.Util in
                let json = Yojson.Basic.from_string response.body in
                let args = json |> member "args" in
                let action_url = args |> member "action" |> to_string in
                let upload_url =
                  if String.length action_url > 1 && String.sub action_url 0 2 = "//" then
                    "https:" ^ action_url
                  else
                    action_url
                in
                let upload_fields =
                  try
                    args
                    |> member "fields"
                    |> to_list
                    |> List.map (fun f ->
                      (f |> member "name" |> to_string, f |> member "value" |> to_string)
                    )
                  with _ -> []
                in
                let asset_id =
                  try args |> member "asset" |> member "asset_id" |> to_string
                  with _ -> json |> member "asset" |> member "asset_id" |> to_string
                in
                let websocket_url =
                  try Some (args |> member "asset" |> member "websocket_url" |> to_string)
                  with _ ->
                    try Some (json |> member "asset" |> member "websocket_url" |> to_string)
                    with _ -> None
                in
                let upload : media_upload = {
                  asset_id;
                  websocket_url;
                  upload_url;
                  upload_fields;
                } in
                on_result (Error_types.Success upload)
              with e ->
                on_result (Error_types.Failure (Error_types.Internal_error (Printf.sprintf "Failed to parse media lease: %s" (Printexc.to_string e))))
            else
              on_result (Error_types.Failure (parse_api_error ~status_code:response.status ~response_body:response.body)))
          (fun err -> on_result (Error_types.Failure (Error_types.Internal_error err))))
      (fun err -> on_result (Error_types.Failure err))
  
  (** Upload media to Reddit's S3 bucket *)
  let upload_media_to_s3 ~upload_url ~upload_fields ~media_content ~mimetype on_result =
    (* Build multipart form with upload fields + file *)
    let field_parts = List.map (fun (name, value) ->
      { name; filename = None; content_type = None; content = value }
    ) upload_fields in
    
    let file_part = {
      name = "file";
      filename = Some "media";
      content_type = Some mimetype;
      content = media_content;
    } in
    
    let parts = field_parts @ [file_part] in
    
    Config.Http.post_multipart ~headers:[] ~parts upload_url
      (fun response ->
        if response.status >= 200 && response.status < 300 then
          on_result (Error_types.Success ())
        else
          on_result (Error_types.Failure (Error_types.Internal_error (Printf.sprintf "S3 upload failed (%d): %s" response.status response.body))))
      (fun err -> on_result (Error_types.Failure (Error_types.Internal_error err)))

  let infer_filename_from_url media_url default_name =
    let stop_at ch default =
      try String.index media_url ch with Not_found -> default
    in
    let stop_q = stop_at '?' (String.length media_url) in
    let stop_h = stop_at '#' (String.length media_url) in
    let stop = min stop_q stop_h in
    let trimmed = String.sub media_url 0 stop in
    try
      let idx = String.rindex trimmed '/' in
      let candidate = String.sub trimmed (idx + 1) (String.length trimmed - idx - 1) in
      if String.length candidate = 0 then default_name else candidate
    with Not_found ->
      if String.length trimmed = 0 then default_name else trimmed

  (** The MIME type to request a lease and upload with. A declared [info]
      decides through {!Social_media_info.upload_mime_type}, which refuses
      a download that contradicts the declaration or is not media at all
      (an error page); without one the download's [Content-Type] is used
      as is and checked by the caller, as before. *)
  let lease_mime_type info ~downloaded =
    match info with
    | Some info -> Social_media_info.upload_mime_type ~detected:(Some downloaded) info
    | None -> Ok downloaded

  (** The lease [filepath]. A declared [info] decides: its filename, else
      [stem] with the extension of [mime_type]. Only URL-only callers get
      the URL's last path segment, as before; with a declaration a signed
      URL's signature segment never becomes the file name. *)
  let lease_filename info ~url ~mime_type ~stem ~default_name =
    match info with
    | Some info -> Social_media_info.upload_filename ~stem ~mime_type info
    | None -> infer_filename_from_url url default_name

  let uploaded_media_url lease =
    match List.assoc_opt "key" lease.upload_fields with
    | Some key when String.length key > 0 ->
        let base =
          if String.length lease.upload_url > 0 && lease.upload_url.[String.length lease.upload_url - 1] = '/' then
            String.sub lease.upload_url 0 (String.length lease.upload_url - 1)
          else
            lease.upload_url
        in
        base ^ "/" ^ key
    | _ -> lease.upload_url

  let normalize_content_type content_type =
    let lowered = String.lowercase_ascii content_type in
    let without_params =
      try
        let idx = String.index lowered ';' in
        String.sub lowered 0 idx
      with Not_found -> lowered
    in
    String.trim without_params

  let download_media_url ~url on_result =
    Config.Http.get ~headers:[] url
      (fun response ->
        if response.status >= 200 && response.status < 300 then
          let mimetype =
            List.assoc_opt "content-type" response.headers
            |> Option.value ~default:"application/octet-stream"
            |> normalize_content_type
          in
          on_result (Error_types.Success (response.body, mimetype))
        else
          on_result (Error_types.Failure (Error_types.Api_error {
            status_code = response.status;
            message = Printf.sprintf "Failed to download media URL (%d)" response.status;
            platform = Platform_types.Reddit;
            raw_response = Some response.body;
            request_id = None;
          })))
      (fun err -> on_result (Error_types.Failure (Error_types.Internal_error err)))

  (** Submit a native video post by uploading media then posting kind=video.

      [video_info] declares the video and [thumbnail_info] the poster at
      [thumbnail_url] (see {!Social_media_info}). A declaration supplies the
      upload lease's file name and MIME type instead of the URL's last path
      segment and the download's [Content-Type]. A [video_info] that is not
      a [Video] is refused before any request; a [thumbnail_info] that is a
      [Video] drops the poster. *)
  let submit_video_post ~account_id ~subreddit ~title ~video_url
      ?video_info ?thumbnail_url ?thumbnail_info ?flair_id ?flair_text ?(nsfw=false) ?(spoiler=false) () on_result =
    let submit_video_request ~access_token ~posted_video_url ?video_poster_url () =
      let api_url = api_base ^ "/api/submit" in
      let base_params = [
        ("api_type", "json");
        ("kind", "video");
        ("sr", subreddit);
        ("title", title);
        ("url", posted_video_url);
        ("nsfw", string_of_bool nsfw);
        ("spoiler", string_of_bool spoiler);
      ] in
      let form_params =
        match video_poster_url with
        | Some poster -> ("video_poster_url", poster) :: base_params
        | None -> base_params
      in
      let form_params = match flair_id with
        | Some id -> ("flair_id", id) :: form_params
        | None -> form_params
      in
      let form_params = match flair_text with
        | Some text -> ("flair_text", text) :: form_params
        | None -> form_params
      in
      let body = Social_core.form_urlencode_kvs form_params in
      let headers = [
        ("Authorization", "Bearer " ^ access_token);
        ("User-Agent", request_user_agent ());
        ("Content-Type", "application/x-www-form-urlencoded");
      ] in
      Config.Http.post ~headers ~body api_url
        (fun response ->
          if response.status >= 200 && response.status < 300 then
            try
              let open Yojson.Basic.Util in
              let json = Yojson.Basic.from_string response.body in
              let errors =
                try json |> member "json" |> member "errors" |> to_list
                with _ -> []
              in
              if List.length errors > 0 then
                on_result (Error_types.Failure (parse_api_error ~status_code:200 ~response_body:response.body))
              else
                let data = json |> member "json" |> member "data" in
                let post_id = data |> member "id" |> to_string in
                on_result (Error_types.Success post_id)
            with e ->
              on_result (Error_types.Failure (Error_types.Internal_error (Printf.sprintf "Failed to parse response: %s" (Printexc.to_string e))))
          else
            on_result (Error_types.Failure (parse_api_error ~status_code:response.status ~response_body:response.body)))
        (fun err -> on_result (Error_types.Failure (Error_types.Internal_error err)))
    in

    let upload_thumbnail_if_any on_success =
      match thumbnail_url, Option.map Social_media_info.kind thumbnail_info with
      | None, _ -> on_success None
      | Some poster_url, _ when String.length poster_url = 0 -> on_success None
      | Some _, Some Platform_types.Video -> on_success None
      | Some poster_url, (Some (Platform_types.Image | Platform_types.Gif) | None) ->
          download_media_url ~url:poster_url
            (fun poster_dl_outcome ->
              match poster_dl_outcome with
              | Error_types.Failure _ -> on_success None
              | Error_types.Partial_success _ ->
                  on_success None
              | Error_types.Success (poster_content, downloaded_mimetype) ->
                  (* The poster is optional: one the declaration cannot vouch
                     for is skipped, as an undeclared non-image one always was. *)
                  match lease_mime_type thumbnail_info ~downloaded:downloaded_mimetype with
                  | Error _ -> on_success None
                  | Ok poster_mimetype ->
                  if not (String.starts_with ~prefix:"image/" poster_mimetype) then
                    on_success None
                  else
                    let poster_media : Platform_types.post_media = {
                      media_type = Platform_types.Image;
                      mime_type = poster_mimetype;
                      file_size_bytes = String.length poster_content;
                      width = None;
                      height = None;
                      duration_seconds = None;
                      alt_text = None;
                    } in
                    match validate_media ~media:poster_media with
                    | Error _ -> on_success None
                    | Ok () ->
                        let poster_filename =
                          lease_filename thumbnail_info ~url:poster_url
                            ~mime_type:poster_mimetype ~stem:"poster" ~default_name:"poster.jpg"
                        in
                        get_media_upload_lease ~account_id ~filename:poster_filename ~mimetype:poster_mimetype
                          (fun poster_lease_outcome ->
                            match poster_lease_outcome with
                            | Error_types.Failure _ -> on_success None
                            | Error_types.Partial_success _ ->
                                on_success None
                            | Error_types.Success poster_lease ->
                                upload_media_to_s3
                                  ~upload_url:poster_lease.upload_url
                                  ~upload_fields:poster_lease.upload_fields
                                  ~media_content:poster_content
                                  ~mimetype:poster_mimetype
                                  (fun poster_upload_outcome ->
                                    match poster_upload_outcome with
                                    | Error_types.Failure _ -> on_success None
                                    | Error_types.Partial_success _ ->
                                        on_success None
                                    | Error_types.Success () ->
                                        on_success (Some (uploaded_media_url poster_lease)))))
    in

    let declared_non_video =
      match Option.map Social_media_info.kind video_info with
      | Some (Platform_types.Image | Platform_types.Gif) -> true
      | Some Platform_types.Video | None -> false
    in
    match validate_post ~title ~media_count:1 () with
    | Error errs -> on_result (Error_types.Failure (Error_types.Validation_error errs))
    | Ok () when declared_non_video ->
        on_result (Error_types.Failure (Error_types.Validation_error [
          Error_types.Media_unsupported_format
            "submit_video_post: video_info declares an image, not a video"
        ]))
    | Ok () ->
        ensure_valid_token ~account_id
          (fun access_token ->
            download_media_url ~url:video_url
              (fun video_dl_outcome ->
                match video_dl_outcome with
                | Error_types.Failure err -> on_result (Error_types.Failure err)
                | Error_types.Partial_success _ ->
                    on_result (Error_types.Failure (Error_types.Internal_error "Unexpected partial success while downloading video"))
                | Error_types.Success (video_content, downloaded_mimetype) ->
                    match lease_mime_type video_info ~downloaded:downloaded_mimetype with
                    | Error error ->
                        on_result (Error_types.Failure (Error_types.Validation_error [ error ]))
                    | Ok video_mimetype ->
                    if not (String.starts_with ~prefix:"video/" video_mimetype) then
                      on_result (Error_types.Failure (Error_types.Validation_error [
                        Error_types.Media_unsupported_format video_mimetype
                      ]))
                    else
                      let video_media : Platform_types.post_media = {
                        media_type = Platform_types.Video;
                        mime_type = video_mimetype;
                        file_size_bytes = String.length video_content;
                        width = None;
                        height = None;
                        duration_seconds = None;
                        alt_text = None;
                      } in
                      match validate_media ~media:video_media with
                      | Error errs -> on_result (Error_types.Failure (Error_types.Validation_error errs))
                      | Ok () ->
                          let video_filename =
                            lease_filename video_info ~url:video_url
                              ~mime_type:video_mimetype ~stem:"video" ~default_name:"video.mp4"
                          in
                          get_media_upload_lease ~account_id ~filename:video_filename ~mimetype:video_mimetype
                            (fun lease_outcome ->
                              match lease_outcome with
                              | Error_types.Failure err -> on_result (Error_types.Failure err)
                              | Error_types.Partial_success _ ->
                                  on_result (Error_types.Failure (Error_types.Internal_error "Unexpected partial success while requesting video upload lease"))
                              | Error_types.Success video_lease ->
                                  upload_media_to_s3
                                    ~upload_url:video_lease.upload_url
                                    ~upload_fields:video_lease.upload_fields
                                    ~media_content:video_content
                                    ~mimetype:video_mimetype
                                    (fun upload_outcome ->
                                      match upload_outcome with
                                      | Error_types.Failure err -> on_result (Error_types.Failure err)
                                      | Error_types.Partial_success _ ->
                                          on_result (Error_types.Failure (Error_types.Internal_error "Unexpected partial success while uploading video to S3"))
                                      | Error_types.Success () ->
                                          let posted_video_url = uploaded_media_url video_lease in
                                          upload_thumbnail_if_any
                                            (fun video_poster_url ->
                                              submit_video_request ~access_token ~posted_video_url ?video_poster_url ())))))
          (fun err -> on_result (Error_types.Failure err))
  
  (** Submit an image post to a subreddit *)
  let submit_image_post ~account_id ~subreddit ~title ~image_url
      ?flair_id ?flair_text ?(nsfw=false) ?(spoiler=false) () on_result =
    (* Validate *)
    match validate_post ~title ~media_count:1 () with
    | Error errs -> on_result (Error_types.Failure (Error_types.Validation_error errs))
    | Ok () ->
        ensure_valid_token ~account_id
          (fun access_token ->
            let api_url = api_base ^ "/api/submit" in
            
            (* Build form data - using image URL directly *)
            let form_params = [
              ("api_type", "json");
              ("kind", "image");
              ("sr", subreddit);
              ("title", title);
              ("url", image_url);
              ("nsfw", string_of_bool nsfw);
              ("spoiler", string_of_bool spoiler);
            ] in
            
            (* Add optional flair *)
            let form_params = match flair_id with
              | Some id -> ("flair_id", id) :: form_params
              | None -> form_params
            in
            let form_params = match flair_text with
              | Some text -> ("flair_text", text) :: form_params
              | None -> form_params
            in
            
            let body = Social_core.form_urlencode_kvs form_params in
            
            let headers = [
              ("Authorization", "Bearer " ^ access_token);
              ("User-Agent", request_user_agent ());
              ("Content-Type", "application/x-www-form-urlencoded");
            ] in
            
            Config.Http.post ~headers ~body api_url
              (fun response ->
                if response.status >= 200 && response.status < 300 then
                  try
                    let open Yojson.Basic.Util in
                    let json = Yojson.Basic.from_string response.body in
                    
                    let errors = 
                      try json |> member "json" |> member "errors" |> to_list
                      with _ -> []
                    in
                    
                    if List.length errors > 0 then
                      on_result (Error_types.Failure (parse_api_error ~status_code:200 ~response_body:response.body))
                    else
                      let data = json |> member "json" |> member "data" in
                      let post_id = data |> member "id" |> to_string in
                      on_result (Error_types.Success post_id)
                  with e ->
                    on_result (Error_types.Failure (Error_types.Internal_error (Printf.sprintf "Failed to parse response: %s" (Printexc.to_string e))))
                else
                  on_result (Error_types.Failure (parse_api_error ~status_code:response.status ~response_body:response.body)))
              (fun err -> on_result (Error_types.Failure (Error_types.Internal_error err))))
          (fun err -> on_result (Error_types.Failure err))
  
  (** Crosspost from another subreddit *)
  let submit_crosspost ~account_id ~subreddit ~title ~original_post_id
      ?flair_id ?flair_text ?(nsfw=false) ?(spoiler=false) () on_result =
    (* Validate title *)
    match validate_title title with
    | Error errs -> on_result (Error_types.Failure (Error_types.Validation_error errs))
    | Ok () ->
        ensure_valid_token ~account_id
          (fun access_token ->
            let api_url = api_base ^ "/api/submit" in
            
            (* Ensure original_post_id has t3_ prefix *)
            let crosspost_fullname = 
              if String.length original_post_id > 3 && String.sub original_post_id 0 3 = "t3_" then
                original_post_id
              else
                "t3_" ^ original_post_id
            in
            
            (* Build form data *)
            let form_params = [
              ("api_type", "json");
              ("kind", "crosspost");
              ("sr", subreddit);
              ("title", title);
              ("crosspost_fullname", crosspost_fullname);
              ("nsfw", string_of_bool nsfw);
              ("spoiler", string_of_bool spoiler);
            ] in
            
            (* Add optional flair *)
            let form_params = match flair_id with
              | Some id -> ("flair_id", id) :: form_params
              | None -> form_params
            in
            let form_params = match flair_text with
              | Some text -> ("flair_text", text) :: form_params
              | None -> form_params
            in
            
            let body = Social_core.form_urlencode_kvs form_params in
            
            let headers = [
              ("Authorization", "Bearer " ^ access_token);
              ("User-Agent", request_user_agent ());
              ("Content-Type", "application/x-www-form-urlencoded");
            ] in
            
            Config.Http.post ~headers ~body api_url
              (fun response ->
                if response.status >= 200 && response.status < 300 then
                  try
                    let open Yojson.Basic.Util in
                    let json = Yojson.Basic.from_string response.body in
                    
                    let errors = 
                      try json |> member "json" |> member "errors" |> to_list
                      with _ -> []
                    in
                    
                    if List.length errors > 0 then
                      on_result (Error_types.Failure (parse_api_error ~status_code:200 ~response_body:response.body))
                    else
                      let data = json |> member "json" |> member "data" in
                      let post_id = data |> member "id" |> to_string in
                      on_result (Error_types.Success post_id)
                  with e ->
                    on_result (Error_types.Failure (Error_types.Internal_error (Printf.sprintf "Failed to parse response: %s" (Printexc.to_string e))))
                else
                  on_result (Error_types.Failure (parse_api_error ~status_code:response.status ~response_body:response.body)))
              (fun err -> on_result (Error_types.Failure (Error_types.Internal_error err))))
          (fun err -> on_result (Error_types.Failure err))
  
  (* [string_ends_with] and [strip_url_suffixes] are no longer used here
     (URL guessing goes through {!Social_media_info.guess_kind}); they stay
     because they are part of the module's public surface. *)
  let string_ends_with ~suffix s =
    let s_len = String.length s in
    let suffix_len = String.length suffix in
    s_len >= suffix_len && String.sub s (s_len - suffix_len) suffix_len = suffix

  let strip_url_suffixes url =
    let stop_at ch default =
      try String.index url ch with Not_found -> default
    in
    let stop_q = stop_at '?' (String.length url) in
    let stop_h = stop_at '#' (String.length url) in
    let stop = min stop_q stop_h in
    String.sub url 0 stop

  (* The URL extensions Reddit media posts accept; the shared table
     ({!Social_media_info.kind_of_extension}) restricted to them. *)
  let reddit_url_extensions =
    [ ".mp4"; ".mov"; ".webm"; ".m4v"; ".avi"; ".mkv";
      ".jpg"; ".jpeg"; ".png"; ".gif"; ".webp" ]

  let is_likely_video_url url =
    match Social_media_info.guess_kind ~extensions:reddit_url_extensions url with
    | Some Platform_types.Video -> true
    | Some (Platform_types.Image | Platform_types.Gif) | None -> false

  let is_likely_image_url url =
    match Social_media_info.guess_kind ~extensions:reddit_url_extensions url with
    | Some (Platform_types.Image | Platform_types.Gif) -> true
    | Some Platform_types.Video | None -> false

  (** The kind of a media item: the declared one when given (final), else
      the URL's guess, [None] when the URL does not say. *)
  let media_kind info url =
    match info with
    | Some info -> Some (Social_media_info.kind info)
    | None ->
        if is_likely_video_url url then Some Platform_types.Video
        else if is_likely_image_url url then Some Platform_types.Image
        else None

  (** Unified post_single function matching other platform APIs

      This function automatically determines the post type based on parameters:
      - If body is provided without url/media: self-post
      - If url is provided without media: link post
      - If media_urls is provided: image or video post (first media URL; for
        a video the second URL is the poster)

      @param account_id Account identifier
      @param subreddit Subreddit to post to (without r/ prefix)
      @param title Post title (required, max 300 chars)
      @param body Optional post body for self-posts
      @param url Optional URL for link posts
      @param media_urls Optional list of media URLs for image posts
      @param media_info What each item of [media_urls] is (see
             {!Social_media_info.align}). A declared kind is final: a
             declared [Video] goes through the native video upload, whose
             lease file name and MIME type then come from the declaration
             (never from the URL), a declared [Image] or [Gif] is posted as
             an image link. Without it the URL's extension decides, and an
             unknown first item tries the video upload, then an image post.
      @param flair_id Optional flair template ID
      @param flair_text Optional flair text
      @param nsfw Mark post as NSFW
      @param spoiler Mark post as spoiler
  *)
  let post_single ~account_id ~subreddit ~title ?body ?url ?(media_urls=[])
      ?(media_info=[])
      ?flair_id ?flair_text ?(nsfw=false) ?(spoiler=false) () on_result =
    let submit_as_image ~image_url =
      submit_image_post ~account_id ~subreddit ~title ~image_url
        ?flair_id ?flair_text ~nsfw ~spoiler () on_result
    in
    let has_image_content_type_unsupported errs =
      List.exists (function
        | Error_types.Media_unsupported_format fmt ->
            let lowered = String.lowercase_ascii fmt in
            String.starts_with ~prefix:"image/" lowered
        | _ -> false
      ) errs
    in

    (* Determine post type based on parameters *)
    match Social_media_info.align ~media_urls media_info with
    | Error error -> on_result (Error_types.Failure (Error_types.Validation_error [ error ]))
    | Ok aligned_info ->
    match List.combine media_urls aligned_info with
    | (media_url, info) :: rest ->
      (* Media post. The second item, if any, is the video poster. *)
      let thumbnail_url, thumbnail_info =
        match rest with
        | (poster_url, poster_info) :: _ -> (Some poster_url, poster_info)
        | [] -> (None, None)
      in
      let submit_as_video ?video_info on_outcome =
        submit_video_post ~account_id ~subreddit ~title ~video_url:media_url
          ?video_info ?thumbnail_url ?thumbnail_info
          ?flair_id ?flair_text ~nsfw ~spoiler () on_outcome
      in
      (match media_kind info media_url with
       | Some Platform_types.Video -> submit_as_video ?video_info:info on_result
       | Some (Platform_types.Image | Platform_types.Gif) -> submit_as_image ~image_url:media_url
       | None ->
           (* Unknown extension: try native video flow first, fallback to image URL post
              only when media type is explicitly non-video. *)
           submit_as_video
             (fun outcome ->
               match outcome with
               | Error_types.Failure (Error_types.Validation_error errs) when has_image_content_type_unsupported errs ->
                   submit_as_image ~image_url:media_url
               | _ -> on_result outcome))
    | [] ->
    match url with
    | Some link_url when String.length link_url > 0 ->
        (* Link post *)
        submit_link_post ~account_id ~subreddit ~title ~url:link_url
          ?flair_id ?flair_text ~nsfw ~spoiler () on_result
    | _ ->
        (* Self-post *)
        submit_self_post ~account_id ~subreddit ~title ?body
          ?flair_id ?flair_text ~nsfw ~spoiler () on_result
  
  (** Delete a post *)
  let delete_post ~account_id ~post_id on_result =
    ensure_valid_token ~account_id
      (fun access_token ->
        let url = api_base ^ "/api/del" in
        
        (* Ensure post_id has t3_ prefix *)
        let full_id = 
          if String.length post_id > 3 && String.sub post_id 0 3 = "t3_" then
            post_id
          else
            "t3_" ^ post_id
        in
        
        let body = Social_core.form_urlencode_kvs [("id", full_id)] in
        
        let headers = [
          ("Authorization", "Bearer " ^ access_token);
          ("User-Agent", request_user_agent ());
          ("Content-Type", "application/x-www-form-urlencoded");
        ] in
        
        Config.Http.post ~headers ~body url
          (fun response ->
            if response.status >= 200 && response.status < 300 then
              on_result (Error_types.Success ())
            else
              on_result (Error_types.Failure (parse_api_error ~status_code:response.status ~response_body:response.body)))
          (fun err -> on_result (Error_types.Failure (Error_types.Internal_error err))))
      (fun err -> on_result (Error_types.Failure err))
  
  (** {1 Rate Limit Header Parsing} *)

  (** Parse Reddit rate limit headers from an HTTP response.

      Reddit includes rate limit info in response headers:
      - X-Ratelimit-Used: approximate number of requests used in the current period
      - X-Ratelimit-Remaining: approximate number of requests remaining
      - X-Ratelimit-Reset: approximate seconds until the current period ends
  *)
  let parse_rate_limit_headers (headers : (string * string) list) : rate_limit_headers =
    let find_header name =
      (* Reddit headers are case-insensitive; try lowercase lookup *)
      let lower_name = String.lowercase_ascii name in
      List.find_map (fun (k, v) ->
        if String.lowercase_ascii k = lower_name then Some v
        else None
      ) headers
    in
    let parse_float_opt s =
      try Some (float_of_string s)
      with Failure _ -> None
    in
    let parse_int_opt s =
      try Some (int_of_string s)
      with Failure _ ->
        (* Reset can be a float representing seconds; truncate to int *)
        try Some (int_of_float (float_of_string s))
        with Failure _ -> None
    in
    {
      used = Option.bind (find_header "x-ratelimit-used") parse_float_opt;
      remaining = Option.bind (find_header "x-ratelimit-remaining") parse_float_opt;
      reset = Option.bind (find_header "x-ratelimit-reset") parse_int_opt;
    }

  (** {1 Subreddit Search} *)

  (** Search for subreddits by keyword using GET /subreddits/search *)
  let search_subreddits ~account_id ~query ?(limit=10) on_result =
    ensure_valid_token ~account_id
      (fun access_token ->
        let url = Printf.sprintf "%s/subreddits/search?q=%s&limit=%d"
          api_base (Uri.pct_encode query) limit in
        let headers = [
          ("Authorization", "Bearer " ^ access_token);
          ("User-Agent", request_user_agent ());
        ] in

        Config.Http.get ~headers url
          (fun response ->
            if response.status >= 200 && response.status < 300 then
              try
                let open Yojson.Basic.Util in
                let json = Yojson.Basic.from_string response.body in
                let children = json |> member "data" |> member "children" |> to_list in
                let subreddits = List.map (fun child ->
                  let data = child |> member "data" in
                  {
                    id = data |> member "id" |> to_string;
                    name = data |> member "display_name" |> to_string;
                    display_name = data |> member "display_name" |> to_string;
                    subscribers = (try data |> member "subscribers" |> to_int with _ -> 0);
                    over18 = (try data |> member "over18" |> to_bool with _ -> false);
                    user_is_moderator = (try data |> member "user_is_moderator" |> to_bool with _ -> false);
                    submission_type = (try Some (data |> member "submission_type" |> to_string) with _ -> None);
                    flair_enabled = (try data |> member "link_flair_enabled" |> to_bool with _ -> false);
                  }
                ) children in
                on_result (Error_types.Success subreddits)
              with e ->
                on_result (Error_types.Failure (Error_types.Internal_error (Printf.sprintf "Failed to parse subreddit search: %s" (Printexc.to_string e))))
            else
              on_result (Error_types.Failure (parse_api_error ~status_code:response.status ~response_body:response.body)))
          (fun err -> on_result (Error_types.Failure (Error_types.Internal_error err))))
      (fun err -> on_result (Error_types.Failure err))

  (** {1 Gallery Posts} *)

  (** Submit a gallery post with multiple images.

      Each image is uploaded via the media asset upload flow, then submitted
      together using the POST /api/submit_gallery_post endpoint.

      @param account_id Account identifier
      @param subreddit Subreddit to post to
      @param title Post title
      @param items List of gallery items (images with optional captions)
      @param media_info One entry per item (see {!Social_media_info.align}).
             A declared item's upload lease file name and MIME type come
             from the declaration instead of its URL's last path segment and
             the download's [Content-Type]. A declared [Video] is refused
             before any request: galleries hold images.
      @param flair_id Optional flair template ID
      @param flair_text Optional flair text
      @param nsfw Mark post as NSFW
      @param spoiler Mark post as spoiler
  *)
  let submit_gallery_post ~account_id ~subreddit ~title ~(items : gallery_item list)
      ?(media_info=[])
      ?flair_id ?flair_text ?(nsfw=false) ?(spoiler=false) () on_result =
    let item_count = List.length items in
    let media_urls = List.map (fun (item : gallery_item) -> item.media_url) items in
    match Social_media_info.align ~media_urls media_info with
    | Error error -> on_result (Error_types.Failure (Error_types.Validation_error [ error ]))
    | Ok aligned_info ->
    let declared_videos =
      List.filter_map
        (fun (url, info) ->
          match Option.map Social_media_info.kind info with
          | Some Platform_types.Video ->
              Some (Error_types.Media_unsupported_format
                      (Printf.sprintf "Reddit galleries take images; media_info declares a video: %s" url))
          | Some (Platform_types.Image | Platform_types.Gif) | None -> None)
        (List.combine media_urls aligned_info)
    in
    match validate_post ~title ~media_count:item_count () with
    | Error errs -> on_result (Error_types.Failure (Error_types.Validation_error errs))
    | Ok () when declared_videos <> [] ->
        on_result (Error_types.Failure (Error_types.Validation_error declared_videos))
    | Ok () ->
        if item_count < 2 then
          (* Gallery posts require at least 2 images per Reddit API. *)
          on_result (Error_types.Failure (Error_types.Api_error {
            status_code = 0;
            message = Printf.sprintf "Gallery posts require at least 2 images, got %d" item_count;
            platform = Platform_types.Reddit;
            raw_response = None;
            request_id = None;
          }))
        else
          ensure_valid_token ~account_id
            (fun access_token ->
              (* Upload all images and collect their asset IDs *)
              let uploaded = ref [] in
              let failed = ref false in

              let rec upload_items remaining_items =
                if !failed then ()
                else match remaining_items with
                | [] ->
                    (* All uploaded, submit the gallery post *)
                    let gallery_items = List.rev !uploaded in
                    let items_json = List.map (fun (asset_id, caption, outbound_url) ->
                      `Assoc [
                        ("media_id", `String asset_id);
                        ("caption", `String (Option.value ~default:"" caption));
                        ("outbound_url", `String (Option.value ~default:"" outbound_url));
                      ]
                    ) gallery_items in
                    let body_json = `Assoc ([
                      ("api_type", `String "json");
                      ("sr", `String subreddit);
                      ("title", `String title);
                      ("nsfw", `Bool nsfw);
                      ("spoiler", `Bool spoiler);
                      ("validate_on_submit", `Bool true);
                      ("show_error_list", `Bool true);
                      ("items", `List items_json);
                    ] @ (match flair_id with Some id -> [("flair_id", `String id)] | None -> [])
                      @ (match flair_text with Some t -> [("flair_text", `String t)] | None -> [])
                    ) in
                    let body = Yojson.Basic.to_string body_json in
                    let api_url = api_base ^ "/api/submit_gallery_post" in
                    let headers = [
                      ("Authorization", "Bearer " ^ access_token);
                      ("User-Agent", request_user_agent ());
                      ("Content-Type", "application/json");
                    ] in
                    Config.Http.post ~headers ~body api_url
                      (fun response ->
                        if response.status >= 200 && response.status < 300 then
                          try
                            let open Yojson.Basic.Util in
                            let json = Yojson.Basic.from_string response.body in
                            let json_obj =
                              try json |> member "json"
                              with _ -> json
                            in
                            let errors =
                              try json_obj |> member "errors" |> to_list
                              with _ -> []
                            in
                            if List.length errors > 0 then
                              on_result (Error_types.Failure (parse_api_error ~status_code:200 ~response_body:response.body))
                            else
                              let data =
                                try json_obj |> member "data"
                                with _ -> json
                              in
                              let post_id = data |> member "id" |> to_string in
                              on_result (Error_types.Success post_id)
                          with e ->
                            on_result (Error_types.Failure (Error_types.Internal_error (Printf.sprintf "Failed to parse gallery response: %s" (Printexc.to_string e))))
                        else
                          on_result (Error_types.Failure (parse_api_error ~status_code:response.status ~response_body:response.body)))
                      (fun err -> on_result (Error_types.Failure (Error_types.Internal_error err)))
                | (item, info) :: rest ->
                    (* Download this image *)
                    download_media_url ~url:item.media_url
                      (fun dl_outcome ->
                        match dl_outcome with
                        | Error_types.Failure err ->
                            failed := true;
                            on_result (Error_types.Failure err)
                        | Error_types.Partial_success _ ->
                            failed := true;
                            on_result (Error_types.Failure (Error_types.Internal_error "Unexpected partial success downloading gallery image"))
                        | Error_types.Success (content, downloaded_mimetype) ->
                            match lease_mime_type info ~downloaded:downloaded_mimetype with
                            | Error error ->
                                failed := true;
                                on_result (Error_types.Failure (Error_types.Validation_error [ error ]))
                            | Ok mimetype ->
                            let filename =
                              lease_filename info ~url:item.media_url ~mime_type:mimetype
                                ~stem:"image" ~default_name:"image.jpg"
                            in
                            get_media_upload_lease ~account_id ~filename ~mimetype
                              (fun lease_outcome ->
                                match lease_outcome with
                                | Error_types.Failure err ->
                                    failed := true;
                                    on_result (Error_types.Failure err)
                                | Error_types.Partial_success _ ->
                                    failed := true;
                                    on_result (Error_types.Failure (Error_types.Internal_error "Unexpected partial success requesting upload lease"))
                                | Error_types.Success lease ->
                                    upload_media_to_s3
                                      ~upload_url:lease.upload_url
                                      ~upload_fields:lease.upload_fields
                                      ~media_content:content
                                      ~mimetype
                                      (fun upload_outcome ->
                                        match upload_outcome with
                                        | Error_types.Failure err ->
                                            failed := true;
                                            on_result (Error_types.Failure err)
                                        | Error_types.Partial_success _ ->
                                            failed := true;
                                            on_result (Error_types.Failure (Error_types.Internal_error "Unexpected partial success uploading to S3"))
                                        | Error_types.Success () ->
                                            uploaded := (lease.asset_id, item.caption, item.outbound_url) :: !uploaded;
                                            upload_items rest)))
              in
              upload_items (List.combine items aligned_info))
            (fun err -> on_result (Error_types.Failure err))

  (** {1 Multi-Subreddit Posting} *)

  (** Post the same content to multiple subreddits.

      Posts are submitted sequentially. Results are collected for each subreddit.
      A failure for one subreddit does not prevent posting to the others.

      @param account_id Account identifier
      @param subreddits List of subreddit names to post to
      @param title Post title
      @param body Optional post body for self-posts
      @param url Optional URL for link posts
      @param media_urls Optional list of media URLs
      @param media_info What each media URL is, as for {!post_single}
      @param flair_id Optional flair template ID
      @param flair_text Optional flair text
      @param nsfw Mark post as NSFW
      @param spoiler Mark post as spoiler
  *)
  let post_to_subreddits ~account_id ~subreddits ~title ?body ?url ?(media_urls=[])
      ?(media_info=[])
      ?flair_id ?flair_text ?(nsfw=false) ?(spoiler=false) () on_result =
    let results = ref [] in
    let rec post_next remaining =
      match remaining with
      | [] ->
          on_result (Error_types.Success (List.rev !results))
      | sub :: rest ->
          post_single ~account_id ~subreddit:sub ~title ?body ?url ~media_urls ~media_info
            ?flair_id ?flair_text ~nsfw ~spoiler ()
            (fun outcome ->
              let result = match outcome with
                | Error_types.Success post_id ->
                    { subreddit = sub; post_id = Some post_id; error = None }
                | Error_types.Partial_success { result = post_id; _ } ->
                    { subreddit = sub; post_id = Some post_id; error = None }
                | Error_types.Failure err ->
                    { subreddit = sub; post_id = None; error = Some (Error_types.error_to_string err) }
              in
              results := result :: !results;
              post_next rest)
    in
    post_next subreddits

  (** {1 OAuth Convenience Functions} *)

  (** Generate OAuth authorization URL *)
  let get_oauth_url ~redirect_uri ~state on_success on_error =
    let client_id = Config.get_env "REDDIT_CLIENT_ID" |> Option.value ~default:"" in
    
    if client_id = "" then
      on_error "Reddit client ID not configured"
    else
      let url = OAuth.get_authorization_url ~client_id ~redirect_uri ~state 
        ~scopes:OAuth.Scopes.moderation ~duration:"permanent" () in
      on_success url
  
  (** Exchange OAuth code for access token and fetch initial data *)
  let exchange_code ~code ~redirect_uri on_success on_error =
    let client_id = Config.get_env "REDDIT_CLIENT_ID" |> Option.value ~default:"" in
    let client_secret = Config.get_env "REDDIT_CLIENT_SECRET" |> Option.value ~default:"" in
    
    if client_id = "" || client_secret = "" then
      on_error "Reddit OAuth credentials not configured"
    else
      let expected_scopes = OAuth.Scopes.moderation in
      let body = Social_core.form_urlencode_kvs [
        ("grant_type", "authorization_code");
        ("code", code);
        ("redirect_uri", redirect_uri);
      ] in
      let auth_string = String.trim client_id ^ ":" ^ String.trim client_secret in
      let headers = [
        ("Content-Type", "application/x-www-form-urlencoded");
        ("Authorization", "Basic " ^ Base64.encode_exn auth_string);
        ("User-Agent", request_user_agent ());
      ] in
      Config.Http.post ~headers ~body OAuth.Metadata.token_endpoint
        (fun response ->
          if response.status >= 200 && response.status < 300 then
            try
              let json = Yojson.Basic.from_string response.body in
              let open Yojson.Basic.Util in
              let access_token = json |> member "access_token" |> to_string in
              let refresh_token =
                try Some (json |> member "refresh_token" |> to_string)
                with _ -> None
              in
              let expires_in =
                try json |> member "expires_in" |> to_int
                with _ -> 3600
              in
              let token_type_str =
                try json |> member "token_type" |> to_string
                with _ -> "bearer"
              in
              let granted_scope_raw =
                try Some (json |> member "scope" |> to_string)
                with _ -> None
              in
              let missing_scopes =
                match granted_scope_raw with
                | None -> expected_scopes
                | Some scope_str ->
                    let granted_scopes =
                      scope_str
                      |> String.map (fun c -> if c = ',' then ' ' else c)
                      |> String.split_on_char ' '
                      |> List.map String.trim
                      |> List.filter (fun s -> String.length s > 0)
                    in
                    List.filter (fun required -> not (List.mem required granted_scopes)) expected_scopes
              in
              if missing_scopes <> [] then
                on_error (Printf.sprintf
                  "Missing required Reddit OAuth scopes: %s"
                  (String.concat ", " missing_scopes))
              else
                let expires_at =
                  let now = Ptime_clock.now () in
                  match Ptime.add_span now (Ptime.Span.of_int_s expires_in) with
                  | Some exp -> Some (Ptime.to_rfc3339 exp)
                  | None -> None
                in
                let credentials = {
                  access_token;
                  refresh_token;
                  expires_at;
                  auth_type = auth_type_of_string token_type_str;
                  scope = granted_scope_raw;
                } in
                on_success credentials
            with e ->
              on_error (Printf.sprintf "Failed to parse OAuth response: %s" (Printexc.to_string e))
          else
            on_error (Printf.sprintf "OAuth exchange failed (%d): %s" response.status response.body))
        on_error
  
  (** Get user info with the current credentials *)
  let get_user_info ~account_id on_result =
    ensure_valid_token ~account_id
      (fun access_token ->
        let module OAuthHttp = OAuth.Make(Config.Http) in
        OAuthHttp.get_user_info ~user_agent:(request_user_agent ()) ~access_token
          (fun user -> on_result (Error_types.Success user))
          (fun err -> on_result (Error_types.Failure (Error_types.Internal_error err))))
      (fun err -> on_result (Error_types.Failure err))
  
  (** {1 Content Validation Helper} *)
  
  (** Validate content (title and optional body) *)
  let validate_content ~title ?body () =
    match validate_post ~title ?body () with
    | Ok () -> Ok ()
    | Error errs -> Error (String.concat "; " (List.map Error_types.validation_error_to_string errs))
end

module Make (Config : CONFIG) = Make_coordinated (struct
  include Config

  let with_refresh_lock ~account_id:_ run on_success on_error =
    run on_success on_error
end)

(** Coordinated credential operations without legacy account-health writes.
    All typed results, credential persistence, and locking are preserved. *)
module Make_credentials_only (Config : COORDINATED_CONFIG) =
  Make_coordinated (struct
    include Config
    let update_health_status = Health_status.ignore_updates
  end)
