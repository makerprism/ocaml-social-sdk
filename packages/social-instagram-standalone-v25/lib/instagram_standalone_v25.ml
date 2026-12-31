(** Instagram Standalone (Business Login) API v25 Provider

    This is a fully independent SDK for Instagram accounts that authenticate
    directly through Instagram's own Business Login flow, rather than through
    Facebook Login. It targets graph.instagram.com instead of graph.facebook.com.

    This package is intentionally separate from social-instagram-graph-v25 to
    allow independent evolution as the two APIs may drift apart.

    CRITICAL REQUIREMENTS:
    - Instagram Business or Creator account ONLY
    - Authenticates via Instagram's own OAuth (not Facebook Login)
    - Two-step publishing process: create container, then publish
    - Images must be publicly accessible URLs

    Rate Limits:
    - 200 API calls/hour per user
    - 25 container creations/hour
    - 25 posts/day
*)

open Social_core

(** {1 API version and endpoints}

    The single source of truth for the Instagram API (Business Login)
    version this package targets. Use these instead of writing ["v25.0"] in
    application code, so that a version bump is a dependency bump. *)

(** Which API (Instagram Login or Unified Login) a client talks to; see
    {!Instagram_standalone_v25_api}. *)
module Api = Instagram_standalone_v25_api

(** Instagram Audio API types, parsing and [audio_configuration]; see
    {!Instagram_standalone_v25_audio}. *)
module Audio = Instagram_standalone_v25_audio

(** Unified Login connect flow ([config_id] login URL, code exchange,
    assigned accounts); see {!Instagram_standalone_v25_unified_oauth}. *)
module Unified_oauth = Instagram_standalone_v25_unified_oauth

(** Graph API version, e.g. ["v25.0"]. *)
let api_version = Api.api_version

(** Typed insights metrics per media product, account totals, the daily
    [follower_count] insight and the absolute profile counts; see
    {!Instagram_standalone_v25_insights}. *)
module Insights = Instagram_standalone_v25_insights

(** Typed post listings retaining the full JSON item. *)
module Posts = Instagram_standalone_v25_posts

(** Unversioned host of the Instagram API with Instagram Login. *)
let graph_api_host = "https://graph.instagram.com"

(** Versioned API base URL, ["https://graph.instagram.com/v25.0"]. *)
let graph_api_base = graph_api_host ^ "/" ^ api_version

(** Instagram Business Login authorization dialog. *)
let oauth_authorize_url = "https://api.instagram.com/oauth/authorize"

(** Short-lived token endpoint (authorization-code exchange). *)
let token_endpoint = "https://api.instagram.com/oauth/access_token"

(** Long-lived token exchange ([ig_exchange_token]); unversioned. *)
let long_lived_token_endpoint = graph_api_host ^ "/access_token"

(** Long-lived token refresh ([ig_refresh_token]); unversioned. *)
let refresh_endpoint = graph_api_host ^ "/refresh_access_token"

(** Typed media comments and replies; see
    {!Instagram_standalone_v25_comments}. *)
module Comments = Instagram_standalone_v25_comments

(** Hosts a [paging.next] / [paging.previous] URL may point at before a
    reader sends the caller's token to it
    ({!Social_meta_graph_paging.resolve_page_url}). *)
let paging_url_hosts = [ "graph.instagram.com" ]

(** Profile type for standalone (Instagram Business Login) OAuth flow *)
type standalone_profile = {
  user_id: string;
  username: string;
  name: string;
  profile_picture_url: string option;
}

(** OAuth 2.0 module for Instagram Standalone (Business Login) flow

    This flow uses Instagram's own OAuth endpoints instead of Facebook Login.
    It is for Instagram Business/Creator accounts that authenticate directly
    through Instagram rather than through Facebook.

    Token types:
    - Short-lived tokens: ~1 hour (from Instagram code exchange)
    - Long-lived tokens: ~60 days (via ig_exchange_token grant)

    Token refresh:
    - Long-lived tokens can be refreshed using ig_refresh_token grant
    - Must refresh before expiration (within 60 days)

    Required configuration values (passed as function parameters):
    - App ID from Facebook Developer Portal (same as Facebook App ID)
    - App Secret
    - Redirect URI (registered callback URL)
*)
module OAuth = struct
  (** Instagram OAuth scopes as an ADT with string fallback for future scopes.
      Use [Custom s] for scopes not yet modeled in the ADT.

      Full list from Meta Developer Portal:
      - instagram_basic: Basic profile fields for Instagram users
      - instagram_business_basic: Business profile fields and media
      - instagram_content_publish: Create organic feed photo/video posts (creator accounts)
      - instagram_business_content_publish: Create organic feed photo/video posts (business accounts)
      - instagram_manage_insights: Access insights for Instagram accounts
      - instagram_business_manage_insights: Access insights for Instagram business accounts
      - instagram_manage_comments: Access and manage comments on business account media
      - instagram_business_manage_comments: Access and manage comments on professional accounts
      - pages_read_engagement: Read engagement data from pages (shared with Facebook)
      - pages_show_list: Access pages managed by user (shared with Facebook)
      - public_profile: Access public profile fields (shared across Meta)
      - read_insights: Read insights data (shared with Facebook)
      - business_management: Business asset management (shared across Meta)
      - email: Access primary email address (shared across Meta)
      - instagram_branded_content_ads_brand: Branded content ads for brands
      - instagram_branded_content_brand: Branded content tools for brands
      - instagram_branded_content_creator: Branded content tools for creators
      - instagram_business_manage_messages: Message management for business accounts
      - instagram_manage_messages: Message management for creator accounts
      - instagram_creator_marketplace_discovery: Discover creators on marketplace
      - instagram_manage_contents: Delete media on behalf of user
      - instagram_manage_engagement: Like/unlike media and comments
      - instagram_shopping_tag_products: Tag products in media
      - instagram_manage_upcoming_events: Manage upcoming events
      - facebook_creator_marketplace_discovery: Discover creators on Facebook marketplace
      - ads_management: Manage ad accounts
      - ads_read: Read ad insights
      - catalog_management: Manage product catalogs
  *)
  type scope =
    | Instagram_basic
    | Instagram_business_basic
    | Instagram_content_publish
    | Instagram_business_content_publish
    | Instagram_manage_insights
    | Instagram_business_manage_insights
    | Instagram_manage_comments
    | Instagram_business_manage_comments
    | Pages_read_engagement
    | Pages_show_list
    | Public_profile
    | Read_insights
    | Business_management
    | Email
    | Instagram_branded_content_ads_brand
    | Instagram_branded_content_brand
    | Instagram_branded_content_creator
    | Instagram_business_manage_messages
    | Instagram_manage_messages
    | Instagram_creator_marketplace_discovery
    | Instagram_manage_contents
    | Instagram_manage_engagement
    | Instagram_shopping_tag_products
    | Instagram_manage_upcoming_events
    | Facebook_creator_marketplace_discovery
    | Ads_management
    | Ads_read
    | Catalog_management
    | Custom of string

  (** Convert a scope to its string representation. *)
  let scope_to_string = function
    | Instagram_basic -> "instagram_basic"
    | Instagram_business_basic -> "instagram_business_basic"
    | Instagram_content_publish -> "instagram_content_publish"
    | Instagram_business_content_publish -> "instagram_business_content_publish"
    | Instagram_manage_insights -> "instagram_manage_insights"
    | Instagram_business_manage_insights -> "instagram_business_manage_insights"
    | Instagram_manage_comments -> "instagram_manage_comments"
    | Instagram_business_manage_comments -> "instagram_business_manage_comments"
    | Pages_read_engagement -> "pages_read_engagement"
    | Pages_show_list -> "pages_show_list"
    | Public_profile -> "public_profile"
    | Read_insights -> "read_insights"
    | Business_management -> "business_management"
    | Email -> "email"
    | Instagram_branded_content_ads_brand -> "instagram_branded_content_ads_brand"
    | Instagram_branded_content_brand -> "instagram_branded_content_brand"
    | Instagram_branded_content_creator -> "instagram_branded_content_creator"
    | Instagram_business_manage_messages -> "instagram_business_manage_messages"
    | Instagram_manage_messages -> "instagram_manage_messages"
    | Instagram_creator_marketplace_discovery -> "instagram_creator_marketplace_discovery"
    | Instagram_manage_contents -> "instagram_manage_contents"
    | Instagram_manage_engagement -> "instagram_manage_engagement"
    | Instagram_shopping_tag_products -> "instagram_shopping_tag_products"
    | Instagram_manage_upcoming_events -> "instagram_manage_upcoming_events"
    | Facebook_creator_marketplace_discovery -> "facebook_creator_marketplace_discovery"
    | Ads_management -> "ads_management"
    | Ads_read -> "ads_read"
    | Catalog_management -> "catalog_management"
    | Custom s -> s

  (** Convert a scope list to the new Meta params[scope] JSON array format.
      Meta changed from ?scope=xxx to ?params[scope]=["xxx","yyy"] *)
  let scopes_to_json_array scopes =
    scopes
    |> List.map scope_to_string
    |> List.map (fun s -> Printf.sprintf "\"%s\"" s)
    |> String.concat ","
    |> Printf.sprintf "[%s]"

  (** Helper to create custom scopes from strings. *)
  let custom_scope s = Custom s

  let compute_app_secret_proof ~app_secret ~access_token =
    let digest = Digestif.SHA256.hmac_string ~key:app_secret access_token in
    Digestif.SHA256.to_hex digest

  let parse_credentials_from_json ?(default_expires_in=3600) json =
    let open Yojson.Basic.Util in
    let access_token = json |> member "access_token" |> to_string in
    let expires_in =
      try json |> member "expires_in" |> to_int
      with _ -> default_expires_in
    in
    let expires_at =
      let now = Ptime_clock.now () in
      match Ptime.add_span now (Ptime.Span.of_int_s expires_in) with
      | Some exp -> Some (Ptime.to_rfc3339 exp)
      | None -> None
    in
    let token_type_str =
      try json |> member "token_type" |> to_string
      with _ -> "Bearer"
    in
    let scope =
      try Some (json |> member "scope" |> to_string)
      with _ -> None
    in
    ({
      access_token;
      refresh_token = None;
      expires_at;
      auth_type = auth_type_of_string token_type_str;
      scope;
    } : credentials)

  (** Graph error body as an SDK error, through the table shared with the
      Facebook and Threads packages ({!Social_meta_graph_error}). *)
  let parse_api_error ~status_code ~response_body =
    Social_meta_graph_error.to_error
      ~platform:Platform_types.Instagram
      ~status_code
      ~required_permissions:["instagram_business_content_publish"]
      ~retry_after_seconds:300
      response_body

  let network_error_of_string err =
    let lower = String.lowercase_ascii err in
    let looks_sensitive =
      List.exists
        (fun needle ->
          try
            ignore (Str.search_forward (Str.regexp_string needle) lower 0);
            true
          with Not_found -> false)
        [ "access_token="; "access_token"; "client_secret"; "authorization" ]
    in
    let safe_err = if looks_sensitive then "[REDACTED_SENSITIVE_TEXT]" else err in
    Social_meta_graph_error.transport_error safe_err

  (** Platform metadata for Instagram Standalone OAuth *)
  module Metadata = struct
    (** Instagram Standalone does NOT support PKCE *)
    let supports_pkce = false

    (** Instagram Standalone supports token refresh via ig_refresh_token grant *)
    let supports_refresh = true

    (** Short-lived tokens last ~1 hour *)
    let short_lived_token_seconds = Some 3600

    (** Long-lived tokens last ~60 days *)
    let long_lived_token_seconds = Some 5184000

    (** Recommended buffer before expiry (7 days) *)
    let refresh_buffer_seconds = 604800

    (** Maximum retry attempts for token operations *)
    let max_refresh_attempts = 5

    (** Authorization endpoint (Instagram's own OAuth dialog) *)
    let authorization_endpoint = oauth_authorize_url

    (** Token endpoint for initial code exchange (Instagram API) *)
    let token_endpoint = token_endpoint

    (** Long-lived token exchange endpoint *)
    let long_lived_token_endpoint = long_lived_token_endpoint

    (** Token refresh endpoint *)
    let refresh_endpoint = refresh_endpoint

    (** Instagram Graph API base URL for standalone flow *)
    let api_base = graph_api_base
  end

  (** Scope definitions for Instagram Standalone (Business Login) *)
  module Scopes = struct
    (** Basic business profile scope *)
    let basic = [Instagram_business_basic]

    (** Content publish scope *)
    let content_publish = [Instagram_business_basic; Instagram_business_content_publish]

    (** Content publish with insights scope *)
    let publish_with_insights = [
      Instagram_business_basic;
      Instagram_business_content_publish;
      Instagram_business_manage_insights;
    ]

    (** Scopes for basic profile read access *)
    let read = basic

    (** Scopes for read + content publishing *)
    let write = content_publish

    (** Scopes the account and media insights endpoints need, as scope
        strings for comparing against a granted-scope string
        ({{:https://developers.facebook.com/docs/instagram-platform/instagram-api-with-instagram-login}Instagram
         API with Instagram Login permissions}). *)
    let insights = [ Instagram_business_manage_insights ] |> List.map scope_to_string

    (** Scopes reading comments on the account's media and managing them
        (replying, hiding) need, as scope strings for comparing against a
        granted-scope string. *)
    let comment_management =
      [ Instagram_business_manage_comments ] |> List.map scope_to_string

    (** Scopes reading the account's direct-message conversations and
        answering them need, as scope strings for comparing against a
        granted-scope string
        ({{:https://developers.facebook.com/documentation/instagram-platform/instagram-api-with-instagram-login/messaging-api}Messaging
         API}). *)
    let messaging =
      [ Instagram_business_manage_messages ] |> List.map scope_to_string
  end

  (** Generate authorization URL for Instagram Standalone OAuth 2.0 flow

      {b Deprecated}: use {!authorize_url}. This builder sends the scopes as
      [params[scope]=["..."]], a form the Business Login documentation does
      not describe. Kept unchanged for existing callers.

      Note: This uses Instagram's own OAuth dialog (not Facebook's).
      The user will log in directly to Instagram and grant permissions.

      @param client_id Instagram App ID (same as Facebook App ID)
      @param redirect_uri Registered callback URL
      @param state CSRF protection state parameter
      @param scopes OAuth scopes to request explicitly
      @return Full authorization URL to redirect user to
  *)
  let get_authorization_url ~client_id ~redirect_uri ~state ~scopes () =
    let scopes_json = scopes_to_json_array scopes in
    let params = [
      ("enable_fb_login", "0");
      ("client_id", client_id);
      ("redirect_uri", redirect_uri);
      ("params[scope]", scopes_json);
      ("response_type", "code");
      ("state", state);
    ] in
    let query = Uri.encoded_of_query (List.map (fun (k, v) -> (k, [v])) params) in
    Printf.sprintf "%s?%s" Metadata.authorization_endpoint query

  (** The Business Login authorization URL: the one supported builder.

      [GET {!oauth_authorize_url}?client_id&redirect_uri&response_type=code&scope=a,b&state]
      with the parameters of
      {{:https://developers.facebook.com/docs/instagram-platform/instagram-api-with-instagram-login/business-login}}
      ("[scope]: A comma-separated or URL-encoded space-separated list").
      Scopes go out comma-separated in the plain [scope] parameter.

      Meta's page shows the dialog on [www.instagram.com/oauth/authorize];
      {!oauth_authorize_url} stays on [api.instagram.com], which this
      package and its consumers have used in production. Change the host
      only with a live authorization test.

      @param scopes Permission names, e.g. [["instagram_business_basic"]];
        use [List.map scope_to_string] for typed scopes.
      @param enable_fb_login [false] hides the "Log in with Facebook" option
        (sent as [enable_fb_login=0]); omitted by default (Meta's default
        shows it).
      @param force_reauth [true] asks for Instagram credentials even when
        the user is logged in.
      @param extra_params Appended as given. *)
  let authorize_url ~client_id ~redirect_uri ~state ~scopes ?enable_fb_login ?force_reauth
      ?(extra_params = []) () =
    let flag name = function
      | Some true -> [ (name, "1") ]
      | Some false -> [ (name, "0") ]
      | None -> []
    in
    let params =
      [ ("client_id", client_id);
        ("redirect_uri", redirect_uri);
        ("response_type", "code");
        ("scope", Social_oauth_scope.join Social_oauth_scope.Comma scopes);
        ("state", state) ]
      @ flag "enable_fb_login" enable_fb_login
      @ (match force_reauth with Some true -> [ ("force_reauth", "true") ] | Some false | None -> [])
      @ extra_params
    in
    let query = Uri.encoded_of_query (List.map (fun (k, v) -> (k, [ v ])) params) in
    Printf.sprintf "%s?%s" Metadata.authorization_endpoint query

  (** {2 Typed token exchange and profile} *)

  (** The short-lived token exchange answer
      ([POST https://api.instagram.com/oauth/access_token],
      {{:https://developers.facebook.com/docs/instagram-platform/instagram-api-with-instagram-login/business-login}}). *)
  type token_exchange = {
    credentials : credentials;
        (** [scope] holds the granted [permissions], comma-joined, when the
            answer has them. *)
    user_id : string;  (** The Instagram professional account id. *)
    permissions : string list option;
        (** What the user actually granted. Business Login lets the user
            untick permissions, so this can be fewer than requested. [None]
            when the answer has no [permissions] member. *)
    expires_in : int option;  (** Seconds, when the answer has it. *)
  }

  let json_field key = function
    | `Assoc fields -> List.assoc_opt key fields
    | `Null | `Bool _ | `Int _ | `Float _ | `String _ | `List _ -> None

  let json_id key json =
    match json_field key json with
    | Some (`String value) when value <> "" -> Some value
    | Some (`Int value) -> Some (string_of_int value)
    | Some (`String _ | `Null | `Bool _ | `Float _ | `List _ | `Assoc _) | None -> None

  (* The documented answer is [{"data": [{access_token, user_id,
     permissions: "a,b"}]}]; the live endpoint has also answered with a flat
     object, where permissions has been seen as an array. Accept both. *)
  let token_exchange_record json =
    match json_field "access_token" json with
    | Some (`String _) -> Some json
    | Some (`Null | `Bool _ | `Int _ | `Float _ | `List _ | `Assoc _) | None -> (
        match json_field "data" json with
        | Some (`List (first :: _)) -> Some first
        | Some (`List [] | `Null | `Bool _ | `Int _ | `Float _ | `String _ | `Assoc _) | None -> None)

  let permissions_of record =
    match json_field "permissions" record with
    | Some (`String joined) -> Some (Social_oauth_scope.split joined)
    | Some (`List items) ->
        Some
          (List.concat_map
             (function
               | `String name -> Social_oauth_scope.split name
               | `Null | `Bool _ | `Int _ | `Float _ | `List _ | `Assoc _ -> [])
             items)
    | Some (`Null | `Bool _ | `Int _ | `Float _ | `Assoc _) | None -> None

  (** Parses a short-lived token exchange body in either shape. *)
  let parse_token_exchange body : (token_exchange, string) Stdlib.result =
    match Yojson.Basic.from_string body with
    | exception Yojson.Json_error message -> Stdlib.Error ("token response is not JSON: " ^ message)
    | json -> (
        match token_exchange_record json with
        | None -> Stdlib.Error "token response has no access_token"
        | Some record -> (
            match json_field "access_token" record, json_id "user_id" record with
            | Some (`String access_token), Some user_id when access_token <> "" ->
                let permissions = permissions_of record in
                let expires_in = Social_token_expiry.expires_in_of_json record in
                let credentials =
                  ({ access_token;
                     refresh_token = None;
                     expires_at =
                       Social_token_expiry.expires_at_of_expires_in (Option.value expires_in ~default:3600);
                     auth_type = auth_type_of_string
                         (match json_field "token_type" record with
                          | Some (`String token_type) -> token_type
                          | Some (`Null | `Bool _ | `Int _ | `Float _ | `List _ | `Assoc _) | None -> "Bearer");
                     scope = Option.map (Social_oauth_scope.join Social_oauth_scope.Comma) permissions }
                    : credentials)
                in
                Stdlib.Ok { credentials; user_id; permissions; expires_in }
            | Some (`String _), None -> Stdlib.Error "token response has no user_id"
            | (Some (`String _ | `Null | `Bool _ | `Int _ | `Float _ | `List _ | `Assoc _) | None), _ ->
                Stdlib.Error "token response has no access_token"))

  (** An Instagram professional account as [GET /me] returns it. Every
      field is [None] unless requested and returned. *)
  type profile = {
    id : string option;  (** App-scoped id. *)
    user_id : string option;  (** Instagram professional account id. *)
    username : string option;
    name : string option;
    account_type : string option;  (** ["Business"] or ["Media_Creator"]. *)
    profile_picture_url : string option;
    followers_count : int option;
    follows_count : int option;
    media_count : int option;
    biography : string option;
    website : string option;
  }

  (** The fields the Instagram Login get-started guide documents for [/me]
      ({{:https://developers.facebook.com/docs/instagram-platform/instagram-api-with-instagram-login/get-started}}).
      [biography] and [website] are IG User fields
      ({{:https://developers.facebook.com/docs/instagram-platform/instagram-graph-api/reference/ig-user}})
      that the guide does not list for Instagram Login; request them
      explicitly with [?fields]. *)
  let profile_fields =
    [ "id"; "user_id"; "username"; "name"; "account_type"; "profile_picture_url";
      "followers_count"; "follows_count"; "media_count" ]

  (** Parses a [/me] body: a flat object, or the [{"data": [{...}]}] form
      the get-started guide shows. [Error] without [id] or [user_id]. *)
  let parse_profile body : (profile, string) Stdlib.result =
    let text record key =
      match json_field key record with
      | Some (`String "") | None -> None
      | Some (`String value) -> Some value
      | Some (`Null | `Bool _ | `Int _ | `Float _ | `List _ | `Assoc _) -> None
    in
    let count record key =
      match json_field key record with
      | Some (`Int value) -> Some value
      | Some (`String value) -> int_of_string_opt value
      | Some (`Null | `Bool _ | `Float _ | `List _ | `Assoc _) | None -> None
    in
    match Yojson.Basic.from_string body with
    | exception Yojson.Json_error message -> Stdlib.Error ("profile response is not JSON: " ^ message)
    | json ->
        let record =
          match json_field "data" json with
          | Some (`List (first :: _)) -> first
          | Some (`List [] | `Null | `Bool _ | `Int _ | `Float _ | `String _ | `Assoc _) | None -> json
        in
        let id = json_id "id" record and user_id = json_id "user_id" record in
        (match id, user_id with
         | None, None -> Stdlib.Error "profile response has no id or user_id"
         | (Some _ | None), _ ->
             Stdlib.Ok
               { id; user_id;
                 username = text record "username";
                 name = text record "name";
                 account_type = text record "account_type";
                 profile_picture_url = text record "profile_picture_url";
                 followers_count = count record "followers_count";
                 follows_count = count record "follows_count";
                 media_count = count record "media_count";
                 biography = text record "biography";
                 website = text record "website" })

  (** Make functor for Standalone OAuth operations that need HTTP client *)
  module Make (Http : HTTP_CLIENT) = struct
    (** Exchange authorization code for short-lived access token

        IMPORTANT: This is a POST with form-encoded body, NOT a GET with query params.
        The Instagram standalone token endpoint requires form body.

        Returns short-lived token (~1 hour) and user_id.
        Call exchange_for_long_lived_token to get a 60-day token.

        @param client_id Instagram App ID
        @param client_secret Instagram App Secret
        @param redirect_uri Registered callback URL
        @param code Authorization code from callback
        @param on_result Continuation receiving api_result with credentials
    *)
    let exchange_code ~client_id ~client_secret ~redirect_uri ~code ?on_response on_result =
      let body = Social_core.form_urlencode_kvs [
        ("client_id", client_id);
        ("client_secret", client_secret);
        ("grant_type", "authorization_code");
        ("redirect_uri", redirect_uri);
        ("code", code);
      ] in
      let headers = [
        ("Content-Type", "application/x-www-form-urlencoded");
      ] in
      let url = Metadata.token_endpoint in

      Http.post ~headers ~body url
        (fun response ->
          (match on_response with Some f -> f response | None -> ());
          if response.status >= 200 && response.status < 300 then
            try
              let json = Yojson.Basic.from_string response.body in
              let open Yojson.Basic.Util in
              let user_id =
                try json |> member "user_id" |> to_string
                with _ ->
                  try json |> member "user_id" |> to_int |> string_of_int
                  with _ -> ""
              in
              let creds = parse_credentials_from_json ~default_expires_in:3600 json in
              if user_id = "" then
                on_result (Error (Error_types.Internal_error "Token exchange response missing user_id"))
              else
              on_result (Ok (creds, user_id))
            with e ->
              on_result (Error (Error_types.Internal_error (Printf.sprintf "Failed to parse standalone token response: %s" (Printexc.to_string e))))
          else
            on_result (Error (parse_api_error ~status_code:response.status ~response_body:response.body)))
        (fun err -> on_result (Error (network_error_of_string err)))

    (** Exchange an authorization code and keep the whole answer:
        credentials, [user_id], the granted [permissions] and [expires_in]
        ({!token_exchange}). Same request as {!exchange_code}, which drops
        [permissions] and stays for compatibility. The token is
        short-lived (~1 hour); continue with
        {!exchange_for_long_lived_token}. *)
    let exchange_code_full ~client_id ~client_secret ~redirect_uri ~code on_result =
      let body = Social_core.form_urlencode_kvs [
        ("client_id", client_id);
        ("client_secret", client_secret);
        ("grant_type", "authorization_code");
        ("redirect_uri", redirect_uri);
        ("code", code);
      ] in
      let headers = [ ("Content-Type", "application/x-www-form-urlencoded") ] in
      Http.post ~headers ~body Metadata.token_endpoint
        (fun response ->
          if response.status >= 200 && response.status < 300 then
            match parse_token_exchange response.body with
            | Stdlib.Ok exchange -> on_result (Stdlib.Ok exchange)
            | Stdlib.Error message -> on_result (Stdlib.Error (Error_types.Internal_error message))
          else
            on_result (Stdlib.Error (parse_api_error ~status_code:response.status ~response_body:response.body)))
        (fun err -> on_result (Stdlib.Error (network_error_of_string err)))

    (** The token's account profile, [GET /me?fields=...] on
        [graph.instagram.com], token-based for OAuth callbacks.

        @param fields Defaults to {!profile_fields}; add ["biography"] or
          ["website"] explicitly.
        @param app_secret Sends [appsecret_proof] when given. *)
    let get_me ~access_token ?(fields = profile_fields) ?app_secret on_result =
      let params =
        [ ("fields", [ String.concat "," fields ]); ("access_token", [ access_token ]) ]
        @ (match app_secret with
           | Some app_secret -> [ ("appsecret_proof", [ compute_app_secret_proof ~app_secret ~access_token ]) ]
           | None -> [])
      in
      let url = Printf.sprintf "%s/me?%s" Metadata.api_base (Uri.encoded_of_query params) in
      Http.get url
        (fun response ->
          if response.status >= 200 && response.status < 300 then
            match parse_profile response.body with
            | Stdlib.Ok profile -> on_result (Stdlib.Ok profile)
            | Stdlib.Error message -> on_result (Stdlib.Error (Error_types.Internal_error message))
          else
            on_result (Stdlib.Error (parse_api_error ~status_code:response.status ~response_body:response.body)))
        (fun err -> on_result (Stdlib.Error (network_error_of_string err)))

    (** Exchange short-lived token for long-lived token (60 days)

        Uses the ig_exchange_token grant type on the Instagram Graph API endpoint.
        This is specific to the Instagram Standalone (Business Login) flow.
        Uses GET with query parameters as per Instagram Basic Display API specification.

        @param client_secret Instagram App Secret
        @param short_lived_token The short-lived token from exchange_code
        @param app_secret Optional app secret for appsecret_proof
        @param on_result Continuation receiving api_result with long-lived credentials
    *)
    let exchange_for_long_lived_token ~client_secret ~short_lived_token ?app_secret ?on_response on_result =
      let params = [
        ("grant_type", ["ig_exchange_token"]);
        ("client_secret", [client_secret]);
        ("access_token", [short_lived_token]);
      ] @
      (match app_secret with
       | Some secret -> [("appsecret_proof", [compute_app_secret_proof ~app_secret:secret ~access_token:short_lived_token])]
       | None -> [])
      in
      let query = Uri.encoded_of_query params in
      let url = Printf.sprintf "%s?%s" Metadata.long_lived_token_endpoint query in

      Http.get url
        (fun response ->
          (match on_response with Some f -> f response | None -> ());
          if response.status >= 200 && response.status < 300 then
            try
              let json = Yojson.Basic.from_string response.body in
              let creds = parse_credentials_from_json ~default_expires_in:5184000 json in
              on_result (Ok creds)
            with e ->
              on_result (Error (Error_types.Internal_error (Printf.sprintf "Failed to parse long-lived token response: %s" (Printexc.to_string e))))
          else
            on_result (Error (parse_api_error ~status_code:response.status ~response_body:response.body)))
        (fun err -> on_result (Error (network_error_of_string err)))

    (** Get Instagram profile for the authenticated standalone user

        Fetches user_id, username, name, and profile_picture_url from the
        Instagram Graph API /me endpoint.

        @param access_token A valid access token (short-lived or long-lived)
        @param on_result Continuation receiving api_result with standalone_profile
    *)
    let get_profile ~access_token ?on_response on_result =
      let params = [
        ("fields", ["id,username,name,profile_picture_url"]);
        ("access_token", [access_token]);
      ] in
      let query = Uri.encoded_of_query params in
      let url = Printf.sprintf "%s/me?%s" Metadata.api_base query in

      Http.get url
        (fun response ->
          (match on_response with Some f -> f response | None -> ());
          if response.status >= 200 && response.status < 300 then
            try
              let json = Yojson.Basic.from_string response.body in
              let open Yojson.Basic.Util in
              let user_id =
                try json |> member "id" |> to_string
                with _ ->
                  try json |> member "user_id" |> to_string
                  with _ ->
                    try json |> member "user_id" |> to_int |> string_of_int
                    with _ -> ""
              in
              if user_id = "" then
                on_result (Error (Error_types.Internal_error "Profile response missing user identifier"))
              else
              let username =
                try json |> member "username" |> to_string
                with _ -> ""
              in
              let name =
                try json |> member "name" |> to_string
                with _ -> ""
              in
              let profile_picture_url =
                try Some (json |> member "profile_picture_url" |> to_string)
                with _ -> None
              in
              on_result (Ok { user_id; username; name; profile_picture_url })
            with e ->
              on_result (Error (Error_types.Internal_error (Printf.sprintf "Failed to parse profile response: %s" (Printexc.to_string e))))
          else
            on_result (Error (parse_api_error ~status_code:response.status ~response_body:response.body)))
        (fun err -> on_result (Error (network_error_of_string err)))

    (** Refresh a long-lived token to extend its validity

        Uses the ig_refresh_token grant on graph.instagram.com/refresh_access_token.

        @param app_secret Optional app secret for appsecret_proof
        @param access_token The current long-lived token to refresh
        @param on_result Continuation receiving api_result with refreshed credentials
    *)
    let refresh_token ?app_secret ~access_token ?on_response on_result =
      let params = [
        ("grant_type", ["ig_refresh_token"]);
        ("access_token", [access_token]);
      ] @
      (match app_secret with
       | Some secret -> [("appsecret_proof", [compute_app_secret_proof ~app_secret:secret ~access_token])]
       | None -> [])
      in
      let query = Uri.encoded_of_query params in
      let url = Printf.sprintf "%s?%s" Metadata.refresh_endpoint query in

      Http.get url
        (fun response ->
          (match on_response with Some f -> f response | None -> ());
          if response.status >= 200 && response.status < 300 then
            try
              let json = Yojson.Basic.from_string response.body in
              let creds = parse_credentials_from_json ~default_expires_in:5184000 json in
              on_result (Ok creds)
            with e ->
              on_result (Error (Error_types.Internal_error (Printf.sprintf "Failed to parse refresh response: %s" (Printexc.to_string e))))
          else
            on_result (Error (parse_api_error ~status_code:response.status ~response_body:response.body)))
        (fun err -> on_result (Error (network_error_of_string err)))
  end
end

(** Reads [permalink] from a [GET /{id}?fields=permalink] response body.
    [Ok None] when the media exists but Meta returns no permalink for it
    (absent, [null] or empty); [Error] when the body is not a JSON object
    or the field is not a string. *)
let parse_permalink_response body : (string option, string) Stdlib.result =
  match Yojson.Basic.from_string body with
  | exception Yojson.Json_error msg -> Error msg
  | `Assoc fields -> (
      match List.assoc_opt "permalink" fields with
      | None | Some `Null | Some (`String "") -> Ok None
      | Some (`String permalink) -> Ok (Some permalink)
      | Some (`Bool _ | `Int _ | `Float _ | `List _ | `Assoc _) ->
          Error "permalink is not a string")
  | `Null | `Bool _ | `Int _ | `Float _ | `String _ | `List _ ->
      Error "expected a JSON object"

(** {1 Rate Limiting Types} *)

(** Rate limit usage information from X-App-Usage header *)
type rate_limit_info = {
  call_count : int;
  total_cputime : int;
  total_time : int;
  percentage_used : float;
}

(** {1 Result types}

    Defined outside the client functors and re-exported inside them, so the
    clients for both APIs ({!Make_coordinated_for}) return the same types. *)

type insight_point = {
  value : int option;
  end_time : string option;
}

type account_audience_insights = {
  account_id : string;
  since : string;
  until : string;
  follower_count : insight_point list;
      (** The daily [follower_count] insight: each point is that day's
          change, not the follower total (that is
          {!Insights.account_counts.followers_count}). Its canonical series
          is [Follows], like Facebook's [page_daily_follows]. *)
  reach : insight_point list;
}

type account_engagement_insights = {
  account_id : string;
  since : string;
  until : string;
  likes : insight_point list;
  views : insight_point list;
  comments : insight_point list;
  shares : insight_point list;
  saves : insight_point list;
  replies : insight_point list;
}

type media_insights = {
  post_id : string;
  views : int option;
  reach : int option;
  saved : int option;
  likes : int option;
  comments : int option;
  shares : int option;
}

type media_item = {
  id : string;
  caption : string option;
  timestamp : string option;
  media_type : string option;
  media_url : string option;
  thumbnail_url : string option;
  permalink : string option;
  media_product_type : string option;
}

(** Configuration shared by {!CONFIG} and {!NONBLOCKING_CONFIG}:
    everything the Instagram Standalone provider needs except the timer. *)
module type BASE_CONFIG = sig
  module Http : HTTP_CLIENT

  val get_env : string -> string option
  val get_credentials : account_id:string -> (credentials -> unit) -> (string -> unit) -> unit
  val update_credentials : account_id:string -> credentials:credentials -> (unit -> unit) -> (string -> unit) -> unit
  val update_health_status : account_id:string -> status:string -> error_message:string option -> (unit -> unit) -> (string -> unit) -> unit
  val get_ig_user_id : account_id:string -> (string -> unit) -> (string -> unit) -> unit

  (** Optional: Called when rate limit info is updated *)
  val on_rate_limit_update : rate_limit_info -> unit
end

(** Configuration module type for Instagram Standalone provider ({!Make}).

    @deprecated [sleep] must return its continuation's result, so it can
    only be implemented by blocking the calling thread. Under Lwt or Eio
    that freezes every other promise for the whole container-polling
    backoff. Implement {!NONBLOCKING_CONFIG} and use {!Make_nonblocking}
    instead. *)
module type CONFIG = sig
  include BASE_CONFIG

  val sleep : float -> (unit -> 'a) -> 'a
end

(** Configuration for {!Make_nonblocking}. The timer is
    {!Social_core.SLEEP}, which a cooperative runtime implements without
    blocking: [let sleep = Social_lwt.Lwt_adapter.sleep] under Lwt. *)
module type NONBLOCKING_CONFIG = sig
  include BASE_CONFIG
  include Social_core.SLEEP
end

(** Make functor to create Instagram Standalone provider with given configuration.
    Container polling waits through [Config.sleep] without blocking. *)
module type COORDINATED_CONFIG = sig
  include NONBLOCKING_CONFIG

  val with_refresh_lock :
    account_id:string ->
    ((Social_core.credentials -> unit) -> (Error_types.error -> unit) -> unit) ->
    (Social_core.credentials -> unit) ->
    (Error_types.error -> unit) -> unit
end

(** The API a client built with {!Make_coordinated_for} talks to. *)
module type API_CHOICE = sig
  val api : Api.t
end

module Make_coordinated_for (Choice : API_CHOICE) (Config : COORDINATED_CONFIG) = struct
  let api = Choice.api

  (* Every request below is built on this base, so one client talks to one
     host: graph.instagram.com (Instagram Login) or graph.facebook.com
     (Unified Login). The request bodies are the same on both. *)
  let graph_api_base = Api.graph_api_base api
  let paging_url_hosts = Api.paging_url_hosts api
  let content_publish_permission = Api.permission_name api Api.Content_publish
  let manage_comments_permission = Api.permission_name api Api.Manage_comments
  let manage_messages_permission = Api.permission_name api Api.Manage_messages
  module OAuth_http = OAuth.Make(Config.Http)

  (** {1 Platform Constants} *)

  let max_caption_length = 2200
  let max_carousel_items = 10
  let max_hashtags = 30
  let min_carousel_items = 2

  (** {1 Validation Functions} *)

  (** Validate a single post's content *)
  let validate_post ~text ?(media_count=0) () =
    let errors = ref [] in

    (* Check caption length *)
    let text_len = String.length text in
    if text_len > max_caption_length then
      errors := Error_types.Text_too_long { length = text_len; max = max_caption_length } :: !errors;

    (* Count hashtags *)
    let hashtag_count =
      let rec count_hashtags str pos acc =
        try
          let idx = String.index_from str pos '#' in
          count_hashtags str (idx + 1) (acc + 1)
        with Not_found -> acc
      in
      count_hashtags text 0 0
    in
    if hashtag_count > max_hashtags then
      errors := Error_types.Too_many_media { count = hashtag_count; max = max_hashtags } :: !errors;

    (* Check media requirement - Instagram requires at least one media item *)
    if media_count = 0 then
      errors := Error_types.Media_required :: !errors;

    (* Check carousel limits *)
    if media_count > max_carousel_items then
      errors := Error_types.Too_many_media { count = media_count; max = max_carousel_items } :: !errors;

    if !errors = [] then Ok ()
    else Error (List.rev !errors)

  (** Validate thread content *)
  let validate_thread ~texts ?(media_counts=[]) () =
    if List.length texts = 0 then
      Error [Error_types.Thread_empty]
    else
      let errors = ref [] in
      List.iteri (fun i text ->
        let media_count =
          try List.nth media_counts i
          with _ -> 0
        in
        match validate_post ~text ~media_count () with
        | Error post_errors ->
            errors := Error_types.Thread_post_invalid { index = i; errors = post_errors } :: !errors
        | Ok () -> ()
      ) texts;
      if !errors = [] then Ok ()
      else Error (List.rev !errors)

  (** Validate media URLs *)
  let validate_media ~media_urls =
    let errors = ref [] in
    List.iter (fun url ->
      if not (String.starts_with ~prefix:"http://" url || String.starts_with ~prefix:"https://" url) then
        errors := Error_types.Invalid_url url :: !errors
    ) media_urls;
    if !errors = [] then Ok ()
    else Error (List.rev !errors)

  (** {1 Rate Limiting} *)

  (** Parse X-App-Usage header *)
  let parse_rate_limit_header headers =
    let parse_usage_number json field =
      try json |> Yojson.Basic.Util.member field |> Yojson.Basic.Util.to_int
      with _ ->
        try
          json
          |> Yojson.Basic.Util.member field
          |> Yojson.Basic.Util.to_float
          |> int_of_float
        with _ -> 0
    in
    try
      let usage_header =
        List.find_opt (fun (k, _) ->
          String.lowercase_ascii k = "x-app-usage"
        ) headers
      in
      match usage_header with
      | Some (_, value) ->
          let json = Yojson.Basic.from_string value in
          let call_count = parse_usage_number json "call_count" in
          let total_cputime = parse_usage_number json "total_cputime" in
          let total_time = parse_usage_number json "total_time" in
          let percentage_used =
            float_of_int (max call_count (max total_cputime total_time))
          in
          Some {
            call_count;
            total_cputime;
            total_time;
            percentage_used;
          }
      | None -> None
    with _ -> None

  (** Update rate limit tracking from response *)
  let update_rate_limits response =
    match parse_rate_limit_header response.headers with
    | Some info -> Config.on_rate_limit_update info
    | None -> ()

  (** {1 Security - App Secret Proof} *)

  (** Compute HMAC-SHA256 app secret proof *)
  let compute_app_secret_proof ~access_token =
    match Config.get_env (Api.app_secret_env api) with
    | Some app_secret ->
        let digest = Digestif.SHA256.hmac_string ~key:app_secret access_token in
        Some (Digestif.SHA256.to_hex digest)
    | None -> None

  (** Parse Instagram API error and return user-friendly message *)
  let parse_error_response response_body status_code =
    try
      let json = Yojson.Basic.from_string response_body in
      let open Yojson.Basic.Util in
      let error_obj = json |> member "error" in
      let error_code =
        try error_obj |> member "code" |> to_int
        with _ -> 0
      in
      let error_message =
        try error_obj |> member "message" |> to_string
        with _ -> response_body
      in

      (* Helper to check if string contains substring (case-insensitive) *)
      let string_contains_s str sub =
        try
          let _ = Str.search_forward (Str.regexp_case_fold (Str.quote sub)) str 0 in
          true
        with Not_found -> false
      in

      (* Map common error codes to user-friendly messages *)
      let friendly_message = match error_code with
        (* OAuth/Authentication errors *)
        | 190 -> "Instagram access token expired or invalid. Please reconnect your Instagram account."
        | 102 -> "Instagram session expired. Please reconnect your account."

        (* Rate limit errors *)
        | 4 -> "Instagram rate limit exceeded. You can post up to 25 times per day. Please try again later."
        | 32 -> "Instagram page rate limit exceeded. Please wait a few minutes before posting again."
        | 613 -> "Too many API calls. Please wait a few minutes and try again."

        (* Content errors *)
        | 100 when string_contains_s (String.lowercase_ascii error_message) "business" ->
            "This Instagram account is not a Business or Creator account. Please convert your account: Instagram Settings > Account > Switch to Professional Account"
        | 100 when string_contains_s (String.lowercase_ascii error_message) "image_url" ->
            "Instagram couldn't access the image URL. Make sure the image is publicly accessible via HTTPS."
        | 100 when string_contains_s (String.lowercase_ascii error_message) "caption" ->
            "Caption is too long. Instagram captions must be 2,200 characters or less."
        | 100 when string_contains_s (String.lowercase_ascii error_message) "creation_id" ->
            "Container not ready for publishing. The image is still being processed. Please wait a moment and try again."

        (* Media errors *)
        | 9004 -> "Instagram couldn't download the image. Ensure the URL is publicly accessible via HTTPS."
        | 9005 -> "Invalid image format. Please use JPEG or PNG images."
        | 352 when string_contains_s (String.lowercase_ascii error_message) "size" ->
            "Image file is too large. Instagram images must be 8 MB or less."

        (* Permission errors *)
        | 10 -> "Missing Instagram permissions. Please reconnect your account and grant all requested permissions."
        | 200 -> "Missing Instagram content publishing permission. Please reconnect and grant " ^ content_publish_permission ^ "."

        (* Generic fallback *)
        | _ -> Printf.sprintf "Instagram API error (%d): %s" error_code error_message
      in

      friendly_message
    with _ ->
      (* Failed to parse JSON error - return raw response *)
      Printf.sprintf "Instagram API error (%d): %s" status_code response_body

  (** Parse API error response and return structured Error_types.error *)
  let parse_api_error ~status_code ~response_body =
    OAuth.parse_api_error ~status_code ~response_body

  let api_error_of_response
      ?(required_permissions = [content_publish_permission]) response =
    Social_meta_graph_error.to_error ~platform:Platform_types.Instagram
      ~status_code:response.status ~required_permissions ~retry_after_seconds:300 response.body

  let story_below_threshold media_product response =
    match media_product, Social_meta_graph_error.of_body response.body with
    | Insights.Story, Some { code = Some 10; message = Some message; _ } ->
        String.equal message "(#10) Not enough viewers for the media to show insights"
    | (Insights.Feed | Insights.Reels | Insights.Story), (Some _ | None) -> false

  let network_error_of_string err =
    OAuth.network_error_of_string err

  let redact_transport_error err =
    err
    |> Str.global_replace (Str.regexp "access_token=[^&[:space:]]+") "access_token=[REDACTED]"
    |> Str.global_replace (Str.regexp "appsecret_proof=[^&[:space:]]+") "appsecret_proof=[REDACTED]"

  let header_value headers name =
    List.find_map (fun (key, value) ->
        if String.equal (String.lowercase_ascii key) name then Some value else None)
      headers

  (* Redaction for diagnostics retained in the detail-preserving envelope:
     whole text when it carries a secret, as the Facebook and Threads
     packages do. The value-regex [redact_transport_error] cannot take a
     secret embedded in Meta's own prose (it stops at the letters of its
     character class), so the envelope does not use it. *)
  let redact_sensitive_diagnostics text =
    let lower = String.lowercase_ascii text in
    let contains marker =
      let marker_len = String.length marker in
      let text_len = String.length lower in
      let rec loop i =
        if i + marker_len > text_len then false
        else String.sub lower i marker_len = marker || loop (i + 1)
      in
      loop 0
    in
    if List.exists contains [ "access_token"; "refresh_token"; "client_secret"; "authorization" ]
    then "[REDACTED_SENSITIVE_TEXT]"
    else text

  (* The detail-preserving counterpart of [api_error_of_response]: a non-2xx
     answer keeps its Graph classification, status, provider codes, trace and
     a body excerpt. [redact_sensitive_diagnostics] replaces text that
     carries a secret before anything is retained; structured codes and
     traces are not prose and stay. *)
  let detailed_response_error ~required_permissions (response : Social_core.response) =
    let retry_after_seconds =
      Option.bind (header_value response.headers "retry-after") (fun value ->
          Option.bind (int_of_string_opt (String.trim value))
            (fun seconds -> if seconds >= 0 then Some seconds else None))
    in
    Social_meta_graph_error.Http_failure
      (Social_meta_graph_error.response_error
         ~platform:Platform_types.Instagram ~status_code:response.status
         ~required_permissions ?retry_after_seconds
         ?request_id:(header_value response.headers "x-fb-trace-id")
         ~redact:redact_sensitive_diagnostics response.body)

  let detailed_transport_failure message =
    Social_meta_graph_error.Transport_failure (redact_transport_error message)

  (** Check if token is expired or expiring soon *)
  let is_token_expired_buffer ~buffer_seconds expires_at_opt =
    Social_token_expiry.is_expired ~buffer_seconds expires_at_opt

  (** Refresh long-lived token (extends validity by 60 days). Instagram
      Login only: a Unified Login system user token does not expire by
      default, and one that does is renewed through the Business
      Integration System User token API, not here, so a refresh fails and
      the client must connect again. *)
  let refresh_token ~access_token on_success on_error =
    match api with
    | Api.Unified_login ->
        on_error "Unified Login access tokens cannot be refreshed here. Reconnect the Instagram account."
    | Api.Instagram_login ->
    let params = [
      ("grant_type", ["ig_refresh_token"]);
      ("access_token", [access_token]);
    ] @
    (match compute_app_secret_proof ~access_token with
     | Some proof -> [("appsecret_proof", [proof])]
     | None -> [])
    in

    let query = Uri.encoded_of_query params in
    let url = Printf.sprintf "%s?%s" refresh_endpoint query in

    Config.Http.get url
      (fun response ->
        update_rate_limits response;
        if response.status >= 200 && response.status < 300 then
          try
            let json = Yojson.Basic.from_string response.body in
            let credentials =
              OAuth.parse_credentials_from_json ~default_expires_in:5184000 json
            in
            on_success credentials
          with e ->
            on_error (Printf.sprintf "Failed to parse refresh response: %s" (Printexc.to_string e))
        else
          on_error (Error_types.error_to_string (api_error_of_response response)))
      (fun err -> on_error (redact_transport_error err))

  (** Ensure valid access token, refreshing if needed *)
  let acquire_credentials ~with_refresh_lock ~reused ~renewed ~account_id on_success on_error =
    let perform_refresh ~credentials on_refresh_success on_refresh_error =
      refresh_token ~access_token:credentials.Social_core.access_token
        on_refresh_success
        (fun err -> on_refresh_error (Error_types.Auth_error (Error_types.Refresh_failed err)))
    in
    Social_refresh.Orchestrator.ensure_with_result ~reused ~renewed
      ~with_refresh_lock
      ~reload_credentials:Config.get_credentials
      ~policy:{ Social_refresh.refresh_window_seconds = (7 * 86400) }
      ~map_persist_error:(fun err ->
        Error_types.Network_error
          (Error_types.Connection_failed
             (Printf.sprintf "Failed to save refreshed token: %s" err)))
      ~account_id
      ~load_credentials:Config.get_credentials
      ~perform_refresh
      ~persist_credentials:Config.update_credentials
      ~update_health:Config.update_health_status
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

  (** {1 Insights (P0 Analytics)} *)

  type nonrec insight_point = insight_point = {
    value : int option;
    end_time : string option;
  }

  type nonrec account_audience_insights = account_audience_insights = {
    account_id : string;
    since : string;
    until : string;
    follower_count : insight_point list;
        (** The daily [follower_count] insight: each point is that day's
            change, not the follower total (that is
            {!Insights.account_counts.followers_count}). Its canonical series
            is [Follows], like Facebook's [page_daily_follows]. *)
    reach : insight_point list;
  }

  type nonrec account_engagement_insights = account_engagement_insights = {
    account_id : string;
    since : string;
    until : string;
    likes : insight_point list;
    views : insight_point list;
    comments : insight_point list;
    shares : insight_point list;
    saves : insight_point list;
    replies : insight_point list;
  }

  type nonrec media_insights = media_insights = {
    post_id : string;
    views : int option;
    reach : int option;
    saved : int option;
    likes : int option;
    comments : int option;
    shares : int option;
  }

  let account_audience_metric_names = [ "follower_count"; "reach" ]

  let account_engagement_metric_names =
    [ "likes"; "views"; "comments"; "shares"; "saves"; "replies" ]

  let media_insight_metric_names =
    [ "views"; "reach"; "saved"; "likes"; "comments"; "shares" ]

  let account_audience_canonical_metric_keys =
    Analytics_normalization.canonical_metric_keys_of_provider_metrics
      ~provider:Analytics_normalization.Instagram
      account_audience_metric_names

  let account_engagement_canonical_metric_keys =
    Analytics_normalization.canonical_metric_keys_of_provider_metrics
      ~provider:Analytics_normalization.Instagram
      account_engagement_metric_names

  let media_insight_canonical_metric_keys =
    Analytics_normalization.canonical_metric_keys_of_provider_metrics
      ~provider:Analytics_normalization.Instagram
      media_insight_metric_names

  let to_canonical_insight_points points =
    points
    |> List.filter_map (fun point ->
           match point.value with
           | Some value ->
               Some (Analytics_types.make_datapoint ?timestamp:point.end_time value)
           | None -> None)

  let to_canonical_optional_point value_opt =
    match value_opt with
    | Some value -> [ Analytics_types.make_datapoint value ]
    | None -> []

  let to_canonical_instagram_series ?time_range ~scope ~provider_metric points =
    match Analytics_normalization.instagram_metric_to_canonical provider_metric with
    | Some metric ->
        Some
          (Analytics_types.make_series
             ?time_range
             ~metric
             ~scope
             ~provider_metric
             points)
    | None -> None

  let to_canonical_account_audience_insights_series
      (account_insights : account_audience_insights) =
    let time_range =
      {
        Analytics_types.since = Some account_insights.since;
        until_ = Some account_insights.until;
        granularity = Some Analytics_types.Day;
      }
    in
    [ ("follower_count", to_canonical_insight_points account_insights.follower_count);
      ("reach", to_canonical_insight_points account_insights.reach) ]
    |> List.filter_map (fun (provider_metric, points) ->
           to_canonical_instagram_series
             ~time_range
             ~scope:Analytics_types.Profile
             ~provider_metric
             points)

  let to_canonical_account_engagement_insights_series
      (account_insights : account_engagement_insights) =
    let time_range =
      {
        Analytics_types.since = Some account_insights.since;
        until_ = Some account_insights.until;
        granularity = Some Analytics_types.Day;
      }
    in
    [ ("likes", to_canonical_insight_points account_insights.likes);
      ("views", to_canonical_insight_points account_insights.views);
      ("comments", to_canonical_insight_points account_insights.comments);
      ("shares", to_canonical_insight_points account_insights.shares);
      ("saves", to_canonical_insight_points account_insights.saves);
      ("replies", to_canonical_insight_points account_insights.replies) ]
    |> List.filter_map (fun (provider_metric, points) ->
           to_canonical_instagram_series
             ~time_range
             ~scope:Analytics_types.Profile
             ~provider_metric
             points)

  let to_canonical_media_insights_series (media_insights : media_insights) =
    [ ("views", to_canonical_optional_point media_insights.views);
      ("reach", to_canonical_optional_point media_insights.reach);
      ("saved", to_canonical_optional_point media_insights.saved);
      ("likes", to_canonical_optional_point media_insights.likes);
      ("comments", to_canonical_optional_point media_insights.comments);
      ("shares", to_canonical_optional_point media_insights.shares) ]
    |> List.filter_map (fun (provider_metric, points) ->
           to_canonical_instagram_series
             ~scope:Analytics_types.Media
             ~provider_metric
             points)

  let int_of_json = function
    | `Int n -> Some n
    | `Float f -> Some (int_of_float f)
    | `String s -> (try Some (int_of_string s) with _ -> None)
    | _ -> None

  let parse_insight_point json =
    let open Yojson.Basic.Util in
    {
      value = int_of_json (json |> member "value");
      end_time = json |> member "end_time" |> to_string_option;
    }

  let parse_metric_points metric_json =
    let open Yojson.Basic.Util in
    let values =
      match metric_json |> member "values" with
      | `List items -> List.map parse_insight_point items
      | _ -> []
    in
    if values <> [] then values
    else
      match metric_json |> member "total_value" |> member "value" |> int_of_json with
      | Some value -> [ { value = Some value; end_time = None } ]
      | None -> []

  let find_metric_points metric_name metric_items =
    List.find_map
      (fun metric_json ->
        let open Yojson.Basic.Util in
        match metric_json |> member "name" |> to_string_option with
        | Some name when name = metric_name -> Some (parse_metric_points metric_json)
        | _ -> None)
      metric_items
    |> Option.value ~default:[]

  let first_metric_value metric_name metric_items =
    let points = find_metric_points metric_name metric_items in
    List.find_map (fun point -> point.value) points

  let parse_account_audience_insights_response ~account_id ~since ~until response_body =
    try
      let open Yojson.Basic.Util in
      let json = Yojson.Basic.from_string response_body in
      let metric_items = json |> member "data" |> to_list in
      Ok
        {
          account_id;
          since;
          until;
          follower_count = find_metric_points "follower_count" metric_items;
          reach = find_metric_points "reach" metric_items;
        }
    with e ->
      Error
        (Error_types.Internal_error
           (Printf.sprintf "Failed to parse account audience insights: %s"
              (Printexc.to_string e)))

  let parse_account_engagement_insights_response ~account_id ~since ~until response_body =
    try
      let open Yojson.Basic.Util in
      let json = Yojson.Basic.from_string response_body in
      let metric_items = json |> member "data" |> to_list in
      Ok
        {
          account_id;
          since;
          until;
          likes = find_metric_points "likes" metric_items;
          views = find_metric_points "views" metric_items;
          comments = find_metric_points "comments" metric_items;
          shares = find_metric_points "shares" metric_items;
          saves = find_metric_points "saves" metric_items;
          replies = find_metric_points "replies" metric_items;
        }
    with e ->
      Error
        (Error_types.Internal_error
           (Printf.sprintf "Failed to parse account engagement insights: %s"
              (Printexc.to_string e)))

  let parse_media_insights_response ~post_id response_body =
    try
      let open Yojson.Basic.Util in
      let json = Yojson.Basic.from_string response_body in
      let metric_items = json |> member "data" |> to_list in
      Ok
        {
          post_id;
          views = first_metric_value "views" metric_items;
          reach = first_metric_value "reach" metric_items;
          saved = first_metric_value "saved" metric_items;
          likes = first_metric_value "likes" metric_items;
          comments = first_metric_value "comments" metric_items;
          shares = first_metric_value "shares" metric_items;
        }
    with e ->
      Error
        (Error_types.Internal_error
           (Printf.sprintf "Failed to parse media insights: %s" (Printexc.to_string e)))

  let token_query_params ~access_token =
    ("access_token", [ access_token ])
    :: (match compute_app_secret_proof ~access_token with
        | Some proof -> [ ("appsecret_proof", [ proof ]) ]
        | None -> [])

  let get_account_audience_insights ~id ~access_token ~since ~until on_result =
    let params =
      [
        ("metric", [ String.concat "," account_audience_metric_names ]);
        ("period", [ "day" ]);
        ("since", [ since ]);
        ("until", [ until ]);
      ]
      @ token_query_params ~access_token
    in
    let query = Uri.encoded_of_query params in
    let url = Printf.sprintf "%s/%s/insights?%s" graph_api_base id query in
    Config.Http.get url
      (fun response ->
        update_rate_limits response;
        if response.status >= 200 && response.status < 300 then
          on_result
            (parse_account_audience_insights_response ~account_id:id ~since ~until
               response.body)
        else on_result (Error (api_error_of_response ~required_permissions:[Api.permission_name api Api.Manage_insights] response)))
      (fun err -> on_result (Error (network_error_of_string err)))

  let get_account_audience_insights_canonical ~id ~access_token ~since ~until on_result =
    get_account_audience_insights ~id ~access_token ~since ~until
      (function
        | Ok insights ->
            on_result (Ok (to_canonical_account_audience_insights_series insights))
        | Error err -> on_result (Error err))

  let get_account_engagement_insights ~id ~access_token ~since ~until on_result =
    let params =
      [
        ("metric_type", [ "total_value" ]);
        ("metric", [ String.concat "," account_engagement_metric_names ]);
        ("period", [ "day" ]);
        ("since", [ since ]);
        ("until", [ until ]);
      ]
      @ token_query_params ~access_token
    in
    let query = Uri.encoded_of_query params in
    let url = Printf.sprintf "%s/%s/insights?%s" graph_api_base id query in
    Config.Http.get url
      (fun response ->
        update_rate_limits response;
        if response.status >= 200 && response.status < 300 then
          on_result
            (parse_account_engagement_insights_response ~account_id:id ~since ~until
               response.body)
        else on_result (Error (api_error_of_response ~required_permissions:[Api.permission_name api Api.Manage_insights] response)))
      (fun err -> on_result (Error (network_error_of_string err)))

  let get_account_engagement_insights_canonical ~id ~access_token ~since ~until on_result =
    get_account_engagement_insights ~id ~access_token ~since ~until
      (function
        | Ok insights ->
            on_result (Ok (to_canonical_account_engagement_insights_series insights))
        | Error err -> on_result (Error err))

  (** Media insights as a fixed record. Without [?media_product] it asks for
      [views,reach,saved,likes,comments,shares], which Meta rejects for
      stories ([saved], [likes], [comments] are FEED/REELS metrics); pass
      [~media_product:Story] to ask only for the supported ones. New code
      should use {!get_media_metrics}, which covers every product's
      metrics. *)
  let get_media_insights ?media_product ~post_id ~access_token on_result =
    let metric_names =
      match media_product with
      | None -> media_insight_metric_names
      | Some product ->
          let supported =
            List.map Insights.media_metric_to_string (Insights.supported_media_metrics product)
          in
          List.filter (fun name -> List.mem name supported) media_insight_metric_names
    in
    let params =
      [
        ("metric", [ String.concat "," metric_names ]);
      ]
      @ token_query_params ~access_token
    in
    let query = Uri.encoded_of_query params in
    let url = Printf.sprintf "%s/%s/insights?%s" graph_api_base post_id query in
    Config.Http.get url
      (fun response ->
        update_rate_limits response;
        if response.status >= 200 && response.status < 300 then
          on_result (parse_media_insights_response ~post_id response.body)
        else if Option.fold ~none:false ~some:(fun product -> story_below_threshold product response) media_product then
          on_result (parse_media_insights_response ~post_id "{\"data\":[]}")
        else on_result (Error (api_error_of_response ~required_permissions:[Api.permission_name api Api.Manage_insights] response)))
      (fun err -> on_result (Error (network_error_of_string err)))

  let get_media_insights_canonical ?media_product ~post_id ~access_token on_result =
    get_media_insights ?media_product ~post_id ~access_token
      (function
        | Ok insights -> on_result (Ok (to_canonical_media_insights_series insights))
        | Error err -> on_result (Error err))

  let get_account_audience_insights_for_account ~account_id ~since ~until on_result =
    ensure_valid_token ~account_id
      (fun access_token ->
        Config.get_ig_user_id ~account_id
          (fun id ->
            get_account_audience_insights ~id ~access_token ~since ~until on_result)
          (fun err ->
            on_result
              (Error (Error_types.Network_error (Error_types.Connection_failed err)))))
      (fun err -> on_result (Error err))

  let get_account_engagement_insights_for_account ~account_id ~since ~until on_result =
    ensure_valid_token ~account_id
      (fun access_token ->
        Config.get_ig_user_id ~account_id
          (fun id ->
            get_account_engagement_insights ~id ~access_token ~since ~until on_result)
          (fun err ->
            on_result
              (Error (Error_types.Network_error (Error_types.Connection_failed err)))))
      (fun err -> on_result (Error err))

  let get_media_insights_for_account ?media_product ~account_id ~post_id on_result =
    ensure_valid_token ~account_id
      (fun access_token -> get_media_insights ?media_product ~post_id ~access_token on_result)
      (fun err -> on_result (Error err))

  (** {1 Typed insights}

      Requests for {!Insights}. Token in the query, as the other insights
      reads of this package. *)

  let get_parsed ?(is_empty_response = fun _ -> false)
      ?(required_permissions = [Api.permission_name api Api.Manage_insights]) ~what url parse on_result =
    Config.Http.get url
      (fun response ->
        update_rate_limits response;
        if (response.status >= 200 && response.status < 300) || is_empty_response response then
          match parse (if is_empty_response response then "{\"data\":[]}" else response.body) with
          | Stdlib.Ok value -> on_result (Stdlib.Ok value)
          | Stdlib.Error msg ->
              on_result
                (Stdlib.Error
                   (Error_types.Internal_error (Printf.sprintf "Failed to parse %s: %s" what msg)))
        else on_result (Stdlib.Error (api_error_of_response ~required_permissions response)))
      (fun err -> on_result (Stdlib.Error (network_error_of_string err)))

  let insights_url ~id params =
    Printf.sprintf "%s/%s/insights?%s" graph_api_base (Uri.pct_encode id) (Uri.encoded_of_query params)

  (** Lifetime media insights for one media product
      ([GET /{media_id}/insights]), {!Insights.default_media_metrics} by
      default. Read the product from the media's [media_product_type]. A
      metric the product does not support is a [Validation_error] before
      any request, since Meta would fail the whole call.
      {{:https://developers.facebook.com/docs/instagram-platform/reference/instagram-media/insights}} *)
  let get_media_metrics ~post_id ~access_token ~media_product ?metrics on_result =
    let metrics = Option.value metrics ~default:(Insights.default_media_metrics media_product) in
    match Insights.unsupported_media_metrics media_product metrics with
    | _ :: _ as unsupported ->
        on_result
          (Stdlib.Error
             (Error_types.Validation_error
                (List.map
                   (fun metric ->
                     Error_types.Option_conflict
                       (Printf.sprintf "%s is not a %s media metric"
                          (Insights.media_metric_to_string metric)
                          (Insights.media_product_to_string media_product)))
                   unsupported)))
    | [] ->
        get_parsed ~is_empty_response:(story_below_threshold media_product) ~what:"media insights"
          (insights_url ~id:post_id
             (("metric", [ String.concat "," (List.map Insights.media_metric_to_string metrics) ])
              :: token_query_params ~access_token))
          Insights.parse_media_insights on_result

  (** {!get_media_metrics} with the account's stored token. *)
  let get_media_metrics_for_account ~account_id ~post_id ~media_product ?metrics on_result =
    ensure_valid_token ~account_id
      (fun access_token -> get_media_metrics ~post_id ~access_token ~media_product ?metrics on_result)
      (fun err -> on_result (Stdlib.Error err))

  (** Account totals over [since]..[until] (Unix timestamps):
      [GET /{id}/insights?metric_type=total_value&period=day],
      {!Insights.default_account_metrics} by default. [views] requires
      [metric_type=total_value].
      {{:https://developers.facebook.com/docs/instagram-platform/api-reference/instagram-user/insights}} *)
  let get_account_totals ~id ~access_token ~since ~until ?(metrics = Insights.default_account_metrics)
      on_result =
    get_parsed ~what:"account insights"
      (insights_url ~id
         ([ ("metric", [ String.concat "," (List.map Insights.account_metric_to_string metrics) ]);
            ("metric_type", [ "total_value" ]);
            ("period", [ "day" ]);
            ("since", [ since ]);
            ("until", [ until ]) ]
          @ token_query_params ~access_token))
      Insights.parse_account_totals on_result

  (** {!get_account_totals} for the stored account's IG user. *)
  let get_account_totals_for_account ~account_id ~since ~until ?metrics on_result =
    ensure_valid_token ~account_id
      (fun access_token ->
        Config.get_ig_user_id ~account_id
          (fun id -> get_account_totals ~id ~access_token ~since ~until ?metrics on_result)
          (fun err ->
            on_result (Stdlib.Error (Error_types.Network_error (Error_types.Connection_failed err)))))
      (fun err -> on_result (Stdlib.Error err))

  (** The daily [follower_count] insight ([period=day], time series): one
      {!Insights.follower_change} per day, never the follower total (that is
      {!get_account_counts}). Meta keeps 30 days of it and returns nothing
      below 100 followers. Verify live: Meta's current reference no longer
      lists this metric in its table. *)
  let get_daily_follower_changes ~id ~access_token ~since ~until on_result =
    get_parsed ~what:"follower_count insights"
      (insights_url ~id
         ([ ("metric", [ "follower_count" ]);
            ("period", [ "day" ]);
            ("since", [ since ]);
            ("until", [ until ]) ]
          @ token_query_params ~access_token))
      Insights.parse_follower_changes on_result

  (** {!get_daily_follower_changes} for the stored account's IG user. *)
  let get_daily_follower_changes_for_account ~account_id ~since ~until on_result =
    ensure_valid_token ~account_id
      (fun access_token ->
        Config.get_ig_user_id ~account_id
          (fun id -> get_daily_follower_changes ~id ~access_token ~since ~until on_result)
          (fun err ->
            on_result (Stdlib.Error (Error_types.Network_error (Error_types.Connection_failed err)))))
      (fun err -> on_result (Stdlib.Error err))

  (** Absolute profile counts: [GET /{id}?fields=id,followers_count,follows_count,media_count].
      [id] may be ["me"].
      {{:https://developers.facebook.com/docs/instagram-platform/instagram-graph-api/reference/ig-user}} *)
  let get_account_counts ~id ~access_token on_result =
    get_parsed ~required_permissions:[Api.permission_name api Api.Basic] ~what:"account counts"
      (Printf.sprintf "%s/%s?%s" graph_api_base (Uri.pct_encode id)
         (Uri.encoded_of_query
            (("fields", [ String.concat "," Insights.account_count_fields ])
             :: token_query_params ~access_token)))
      Insights.parse_account_counts on_result

  (** {!get_account_counts} for the stored account's IG user. *)
  let get_account_counts_for_account ~account_id on_result =
    ensure_valid_token ~account_id
      (fun access_token ->
        Config.get_ig_user_id ~account_id
          (fun id -> get_account_counts ~id ~access_token on_result)
          (fun err ->
            on_result (Error (Error_types.Network_error (Error_types.Connection_failed err)))))
      (fun err -> on_result (Error err))

  (* The URL extensions Instagram accepts; the shared table
     ({!Social_media_info.kind_of_extension}) restricted to them. AVI is in
     the shared table but not here, and is reported as unsupported. *)
  let instagram_url_extensions =
    [ ".mp4"; ".mov"; ".m4v"; ".webm"; ".mpeg"; ".mkv";
      ".jpg"; ".jpeg"; ".png"; ".gif"; ".webp" ]

  (** Media type detection from URL.
      Recognizes common image and video extensions. URLs without a recognized
      extension (e.g. presigned S3 URLs with no extension) return `Unknown so
      callers that already know the media type can proceed. *)
  let classify_media_url url =
    match Social_media_info.extension_of_url url with
    | Some ".avi" -> `Unsupported ".avi"
    | Some _ | None ->
        (match Social_media_info.guess_kind ~extensions:instagram_url_extensions url with
         | Some Platform_types.Video -> `Video
         | Some (Platform_types.Image | Platform_types.Gif) -> `Image
         | None -> `Unknown)

  (** {!classify_media_url}, unless the caller declared the kind: a declared
      kind is final ([Gif] is an image on Instagram) and the URL is not
      looked at. *)
  let classify_media info url =
    match Option.map Social_media_info.kind info with
    | Some Platform_types.Video -> `Video
    | Some (Platform_types.Image | Platform_types.Gif) -> `Image
    | None -> classify_media_url url

  (** Whether to create a VIDEO container: unknown and unsupported URLs
      default to video, as they always have for URL-only callers. *)
  let posts_as_video info url =
    match classify_media info url with
    | `Video | `Unknown | `Unsupported _ -> true
    | `Image -> false

  let detect_media_type url =
    match classify_media_url url with
    | `Video | `Unknown | `Unsupported _ -> "VIDEO"
    | `Image -> "IMAGE"

  let validate_supported_media_urls ~media_urls =
    let errors = List.filter_map (fun url ->
      match classify_media_url url with
      | `Image | `Video | `Unknown -> None
      | `Unsupported ext ->
          Some (Error_types.Media_unsupported_format (Printf.sprintf "Unsupported media format '%s': %s" ext url))
    ) media_urls in
    match errors with
    | [] -> Ok ()
    | errs -> Error errs

  (** {1 Tagging helper} *)

  (** Build optional tagging and location parameters for container creation.
      All JSON values go through Yojson so a username containing JSON-special
      characters cannot break the payload. *)
  let tagging_params ?(user_tags=[]) ?location_id ?(collaborators=[]) () =
    let user_tag_params = match user_tags with
      | [] -> []
      | tags ->
          let json =
            `List (List.map (fun (username, x, y) ->
              `Assoc [ ("username", `String username); ("x", `Float x); ("y", `Float y) ]
            ) tags)
          in
          [("user_tags", Yojson.Basic.to_string json)]
    in
    let location_params = match location_id with
      | Some loc -> [("location_id", loc)]
      | None -> []
    in
    let collab_params = match collaborators with
      | [] -> []
      | collabs ->
          let json = `List (List.map (fun c -> `String c) collabs) in
          [("collaborators", Yojson.Basic.to_string json)]
    in
    user_tag_params @ location_params @ collab_params

  (** Build the [user_tags] parameter for story containers. Story mentions are
      username-only (coordinates are optional on stories and the API mention
      has no visual rendering, so we never send x/y). *)
  let story_user_tag_params = function
    | [] -> []
    | usernames ->
        let json =
          `List (List.map (fun u -> `Assoc [ ("username", `String u) ]) usernames)
        in
        [("user_tags", Yojson.Basic.to_string json)]

  (** Step 1a: Create single image container *)
  let create_image_container ~ig_user_id ~access_token ~image_url ~caption ~alt_text ~is_carousel_item ?(user_tags=[]) ?location_id ?(collaborators=[]) on_result =
    let url = Printf.sprintf "%s/%s/media" graph_api_base ig_user_id in

    let base_params = [
      ("image_url", image_url);
    ] in

    (* Add alt text if provided *)
    let base_with_alt = match alt_text with
      | Some alt when String.length alt > 0 ->
          ("custom_accessibility_caption", alt) :: base_params
      | _ -> base_params
    in

    let params =
      (if is_carousel_item then
        (* Carousel items don't include caption, and mark as carousel item *)
        ("is_carousel_item", "true") :: base_with_alt
      else
        (* Regular posts include caption *)
        ("caption", caption) :: base_with_alt) @
      (tagging_params ~user_tags ?location_id ~collaborators ()) @
      (* Add app secret proof if available *)
      (match compute_app_secret_proof ~access_token with
       | Some proof -> [("appsecret_proof", proof)]
       | None -> [])
    in

    let body = Social_core.form_urlencode_kvs params in
    let headers = [
      ("Content-Type", "application/x-www-form-urlencoded");
      ("Authorization", Printf.sprintf "Bearer %s" access_token);
    ] in

    Config.Http.post ~headers ~body url
      (fun response ->
        update_rate_limits response;
        if response.status >= 200 && response.status < 300 then
          try
            let open Yojson.Basic.Util in
            let json = Yojson.Basic.from_string response.body in
            let container_id = json |> member "id" |> to_string in
            on_result (Ok container_id)
          with e ->
            on_result (Error (Error_types.Internal_error (Printf.sprintf "Failed to parse container response: %s" (Printexc.to_string e))))
        else
          on_result (Error (api_error_of_response response)))
      (fun err -> on_result (Error (network_error_of_string err)))

  (** Step 1b: Create video container *)
  let create_video_container ~ig_user_id ~access_token ~video_url ~caption ~alt_text ~media_type ~is_carousel_item ?(user_tags=[]) ?location_id ?(collaborators=[]) ?share_to_feed ?cover_url ?thumb_offset ?audio_name ?audio on_result =
    let url = Printf.sprintf "%s/%s/media" graph_api_base ig_user_id in

    let base_params = [
      ("media_type", media_type);
      ("video_url", video_url);
    ] in

    (* Add alt text if provided *)
    let base_with_alt = match alt_text with
      | Some alt when String.length alt > 0 ->
          ("custom_accessibility_caption", alt) :: base_params
      | _ -> base_params
    in

    (* Add reel-specific parameters *)
    let reel_params =
      (match share_to_feed with
       | Some true -> [("share_to_feed", "true")]
       | Some false -> [("share_to_feed", "false")]
       | None -> []) @
      (match cover_url with
       | Some u -> [("cover_url", u)]
       | None -> []) @
      (match thumb_offset with
       | Some ms -> [("thumb_offset", string_of_int ms)]
       | None -> []) @
      (match audio_name with
       | Some name -> [("audio_name", name)]
       | None -> []) @
      (match audio with
       | Some config -> [("audio_configuration", Audio.configuration_json config)]
       | None -> [])
    in

    let params =
      (if is_carousel_item then
        (* Carousel items don't include caption, and mark as carousel item *)
        ("is_carousel_item", "true") :: base_with_alt
      else
        (* Regular posts include caption *)
        ("caption", caption) :: base_with_alt) @
      (tagging_params ~user_tags ?location_id ~collaborators ()) @
      reel_params @
      (* Add app secret proof if available *)
      (match compute_app_secret_proof ~access_token with
       | Some proof -> [("appsecret_proof", proof)]
       | None -> [])
    in

    let body = Social_core.form_urlencode_kvs params in
    let headers = [
      ("Content-Type", "application/x-www-form-urlencoded");
      ("Authorization", Printf.sprintf "Bearer %s" access_token);
    ] in

    Config.Http.post ~headers ~body url
      (fun response ->
        update_rate_limits response;
        if response.status >= 200 && response.status < 300 then
          try
            let open Yojson.Basic.Util in
            let json = Yojson.Basic.from_string response.body in
            let container_id = json |> member "id" |> to_string in
            on_result (Ok container_id)
          with e ->
            on_result (Error (Error_types.Internal_error (Printf.sprintf "Failed to parse video container response: %s" (Printexc.to_string e))))
        else
          on_result (Error (api_error_of_response response)))
      (fun err -> on_result (Error (network_error_of_string err)))

  (** Step 1c: Create carousel container from child containers.
      [collaborators] belong on this parent container; the item containers do
      not take them. *)
  let create_carousel_container ~ig_user_id ~access_token ~children_ids ~caption ?(collaborators=[]) on_result =
    let url = Printf.sprintf "%s/%s/media" graph_api_base ig_user_id in

    let params = [
      ("media_type", "CAROUSEL");
      ("children", String.concat "," children_ids);
      ("caption", caption);
    ] @
    (tagging_params ~collaborators ()) @
    (* Add app secret proof if available *)
    (match compute_app_secret_proof ~access_token with
     | Some proof -> [("appsecret_proof", proof)]
     | None -> [])
    in

    let body = Social_core.form_urlencode_kvs params in
    let headers = [
      ("Content-Type", "application/x-www-form-urlencoded");
      ("Authorization", Printf.sprintf "Bearer %s" access_token);
    ] in

    Config.Http.post ~headers ~body url
      (fun response ->
        update_rate_limits response;
        if response.status >= 200 && response.status < 300 then
          try
            let open Yojson.Basic.Util in
            let json = Yojson.Basic.from_string response.body in
            let container_id = json |> member "id" |> to_string in
            on_result (Ok container_id)
          with e ->
            on_result (Error (Error_types.Internal_error (Printf.sprintf "Failed to parse carousel container response: %s" (Printexc.to_string e))))
        else
          on_result (Error (api_error_of_response response)))
      (fun err -> on_result (Error (network_error_of_string err)))

  (** Step 2: Publish container *)
  let publish_container ~ig_user_id ~access_token ~container_id on_result =
    let url = Printf.sprintf "%s/%s/media_publish" graph_api_base ig_user_id in

    let params = [
      ("creation_id", container_id);
    ] @
    (* Add app secret proof if available *)
    (match compute_app_secret_proof ~access_token with
     | Some proof -> [("appsecret_proof", proof)]
     | None -> [])
    in

    let body = Social_core.form_urlencode_kvs params in
    let headers = [
      ("Content-Type", "application/x-www-form-urlencoded");
      ("Authorization", Printf.sprintf "Bearer %s" access_token);
    ] in

    Config.Http.post ~headers ~body url
      (fun response ->
        update_rate_limits response;
        if response.status >= 200 && response.status < 300 then
          try
            let open Yojson.Basic.Util in
            let json = Yojson.Basic.from_string response.body in
            let media_id = json |> member "id" |> to_string in
            on_result (Ok media_id)
          with e ->
            on_result (Error (Error_types.Internal_error (Printf.sprintf "Failed to parse publish response: %s" (Printexc.to_string e))))
        else
          on_result (Error (api_error_of_response response)))
      (fun err -> on_result (Error (network_error_of_string err)))

  (** Check container status *)
  let check_container_status ~container_id ~access_token on_result =
    let proof_params = match compute_app_secret_proof ~access_token with
      | Some proof -> [("appsecret_proof", [proof])]
      | None -> []
    in
    let query_params = [("fields", ["status_code,status"])] @ proof_params in
    let query = Uri.encoded_of_query query_params in
    let url = Printf.sprintf "%s/%s?%s" graph_api_base container_id query in

    let headers = [
      ("Authorization", Printf.sprintf "Bearer %s" access_token);
    ] in

    Config.Http.get ~headers url
      (fun response ->
        update_rate_limits response;
        if response.status >= 200 && response.status < 300 then
          try
            let json = Yojson.Basic.from_string response.body in
            let open Yojson.Basic.Util in
            let status_code = json |> member "status_code" |> to_string in
            let status = json |> member "status" |> to_string_option |> Option.value ~default:"UNKNOWN" in
            on_result (Ok (status_code, status))
          with e ->
            on_result (Error (Error_types.Internal_error (Printf.sprintf "Failed to parse status: %s" (Printexc.to_string e))))
        else
          on_result (Error (api_error_of_response response)))
      (fun err -> on_result (Error (network_error_of_string err)))

  (** Poll container status with exponential backoff *)
  let rec poll_container_status ~container_id ~access_token ~ig_user_id ~attempt ~max_attempts on_success on_error =
    if attempt > max_attempts then
      on_error (Printf.sprintf "Container still processing after %d attempts. Try publishing again in a few minutes." max_attempts)
    else
      (* Exponential backoff: 2s, 3s, 5s, 8s, 13s *)
      let delay = match attempt with
        | 1 -> 2.0
        | 2 -> 3.0
        | 3 -> 5.0
        | 4 -> 8.0
        | _ -> 13.0
      in

      Config.sleep ~seconds:delay (fun () ->
        check_container_status ~container_id ~access_token
          (function
            | Ok (status_code, status) ->
                (match status_code with
                | "FINISHED" ->
                    (* Container ready - publish it *)
                    publish_container ~ig_user_id ~access_token ~container_id
                      (function
                        | Ok media_id -> on_success media_id
                        | Error e -> on_error (Error_types.error_to_string e))
                | "ERROR" ->
                    (* Container processing failed *)
                    let error_detail = if status <> "UNKNOWN" && status <> ""
                      then Printf.sprintf ": %s" status
                      else "" in
                    on_error (Printf.sprintf "Instagram container processing failed%s" error_detail)
                | "IN_PROGRESS" ->
                    (* Still processing - retry with next attempt *)
                    poll_container_status ~container_id ~access_token ~ig_user_id
                      ~attempt:(attempt + 1) ~max_attempts on_success on_error
                | _ ->
                    (* Unknown status code - keep polling until max attempts *)
                    poll_container_status ~container_id ~access_token ~ig_user_id
                      ~attempt:(attempt + 1) ~max_attempts on_success on_error)
            | Error _err ->
                (* Status check failed - retry until max attempts *)
                poll_container_status ~container_id ~access_token ~ig_user_id
                  ~attempt:(attempt + 1) ~max_attempts on_success on_error))
        on_error

  (** Create child containers for carousel (recursive). [media_info] is
      aligned with [media_urls_with_alt] (see {!Social_media_info.align};
      callers validate the length first) and consumed in step. *)
  let rec create_carousel_children ~ig_user_id ~access_token ~media_urls_with_alt ?(media_info=[]) ~index ~acc on_success on_error =
    match media_urls_with_alt with
    | [] -> on_success (List.rev acc)
    | (url, alt_text) :: rest ->
        let info, rest_info =
          match media_info with
          | [] -> (None, [])
          | info :: rest_info -> (info, rest_info)
        in
        (match posts_as_video info url with
        | true ->
            (* Create video carousel item *)
            create_video_container ~ig_user_id ~access_token ~video_url:url
              ~caption:"" ~alt_text ~media_type:"VIDEO" ~is_carousel_item:true
              (function
                | Ok child_id ->
                    create_carousel_children ~ig_user_id ~access_token
                      ~media_urls_with_alt:rest ~media_info:rest_info ~index:(index + 1)
                      ~acc:(child_id :: acc) on_success on_error
                | Error e -> on_error (Error_types.error_to_string e))
        | false ->
            (* Create image carousel item *)
            create_image_container ~ig_user_id ~access_token ~image_url:url
              ~caption:"" ~alt_text ~is_carousel_item:true
              (function
                | Ok child_id ->
                    create_carousel_children ~ig_user_id ~access_token
                      ~media_urls_with_alt:rest ~media_info:rest_info ~index:(index + 1)
                      ~acc:(child_id :: acc) on_success on_error
                | Error e -> on_error (Error_types.error_to_string e)))

  (** Post to Instagram with two-step process *)
  (* [collaborators] are Instagram usernames invited as co-authors. The
     invited account must accept before the post appears as co-authored.
     Meta's IG User Media reference allows them on feed images, Reels and
     carousels (up to 3, not on Stories). On a carousel they go on the parent
     container.
     [media_info] declares what each item of [media_urls] is (see
     {!Social_media_info.align}). Without a declaration the kind comes from
     the URL's extension, and a URL without a recognized one is posted as a
     VIDEO, so an extensionless image needs a declared [Image]. *)
  let post_single ~account_id ~text ~media_urls ?(alt_texts=[]) ?(media_info=[]) ?(collaborators=[]) ?location_id on_result =
    let media_count = List.length media_urls in

    match Social_media_info.align ~media_urls media_info with
    | Error error -> on_result (Error_types.Failure (Error_types.Validation_error [ error ]))
    | Ok aligned_info ->
    (* Validate content first - includes media count check *)
    match validate_post ~text ~media_count () with
    | Error errs -> on_result (Error_types.Failure (Error_types.Validation_error errs))
    | Ok () ->
        (* Validate media URLs are accessible *)
        match validate_media ~media_urls with
        | Error errs -> on_result (Error_types.Failure (Error_types.Validation_error errs))
        | Ok () ->
            (* The extension check only guards the URL guess; a declared
               item skips it. *)
            let undeclared_urls =
              List.filter_map
                (fun (url, info) -> match info with None -> Some url | Some _ -> None)
                (List.combine media_urls aligned_info)
            in
            (match validate_supported_media_urls ~media_urls:undeclared_urls with
             | Error errs -> on_result (Error_types.Failure (Error_types.Validation_error errs))
             | Ok () ->
                 if media_count > 1 then
                   (* Carousel post with 2-10 items *)
                   ensure_valid_token ~account_id
                     (fun access_token ->
                       Config.get_ig_user_id ~account_id
                         (fun ig_user_id ->
                           (* Pair URLs with alt text *)
                           let media_urls_with_alt = List.mapi (fun i url ->
                             let alt_text = try List.nth alt_texts i with _ -> None in
                             (url, alt_text)
                           ) media_urls in
                           (* Step 1: Create child containers for each media item *)
                           create_carousel_children ~ig_user_id ~access_token ~media_urls_with_alt
                             ~media_info:aligned_info ~index:0 ~acc:[]
                             (fun children_ids ->
                               (* Step 2: Create parent carousel container.
                                  location_id is intentionally not forwarded:
                                  the Graph API does not support a location on
                                  carousels (only single image/video and Reels). *)
                               create_carousel_container ~ig_user_id ~access_token
                                 ~children_ids ~caption:text ~collaborators
                                 (function
                                   | Ok carousel_id ->
                                       (* Step 3: Poll carousel status and publish when ready *)
                                       poll_container_status ~container_id:carousel_id
                                         ~access_token ~ig_user_id ~attempt:1 ~max_attempts:10
                                         (fun media_id -> on_result (Error_types.Success media_id))
                                         (fun err -> on_result (Error_types.Failure
                                           (Error_types.Internal_error err)))
                                   | Error e -> on_result (Error_types.Failure e)))
                             (fun err -> on_result (Error_types.Failure
                               (Error_types.Internal_error err))))
                         (fun err -> on_result (Error_types.Failure
                           (Error_types.Internal_error err))))
                     (fun err -> on_result (Error_types.Failure err))
                 else
                   (* Single image or video post *)
                   ensure_valid_token ~account_id
                     (fun access_token ->
                       Config.get_ig_user_id ~account_id
                         (fun ig_user_id ->
                           let media_url = List.hd media_urls in
                           let info = Option.join (List.nth_opt aligned_info 0) in
                           let alt_text = try List.nth alt_texts 0 with _ -> None in

                           (* Step 1: Create container based on media type *)
                           match posts_as_video info media_url with
                           | true ->
                               create_video_container ~ig_user_id ~access_token ~video_url:media_url
                                 ~caption:text ~alt_text ~media_type:"VIDEO" ~is_carousel_item:false
                                 ~collaborators ?location_id
                                 (function
                                   | Ok container_id ->
                                       (* Step 2: Poll container status and publish when ready *)
                                       poll_container_status ~container_id ~access_token ~ig_user_id
                                         ~attempt:1 ~max_attempts:10
                                         (fun media_id -> on_result (Error_types.Success media_id))
                                         (fun err -> on_result (Error_types.Failure
                                           (Error_types.Internal_error err)))
                                   | Error e -> on_result (Error_types.Failure e))
                           | false ->
                               create_image_container ~ig_user_id ~access_token ~image_url:media_url
                                 ~caption:text ~alt_text ~is_carousel_item:false
                                 ~collaborators ?location_id
                                 (function
                                   | Ok container_id ->
                                       (* Step 2: Poll container status and publish when ready *)
                                       poll_container_status ~container_id ~access_token ~ig_user_id
                                         ~attempt:1 ~max_attempts:10
                                         (fun media_id -> on_result (Error_types.Success media_id))
                                         (fun err -> on_result (Error_types.Failure
                                           (Error_types.Internal_error err)))
                                   | Error e -> on_result (Error_types.Failure e)))
                         (fun err -> on_result (Error_types.Failure
                           (Error_types.Internal_error err))))
                     (fun err -> on_result (Error_types.Failure err)))

  (** {1 Comment Posting (H1)} *)

  (** Post a comment on a media object

      Requires the instagram_manage_comments permission.

      @param media_id The ID of the media to comment on
      @param access_token Valid access token
      @param message The comment text
      @param on_result Continuation receiving api_result with the new comment ID
  *)
  let post_comment ~media_id ~access_token ~message on_result =
    let url = Printf.sprintf "%s/%s/comments" graph_api_base media_id in

    let params = [
      ("message", message);
    ] @
    (match compute_app_secret_proof ~access_token with
     | Some proof -> [("appsecret_proof", proof)]
     | None -> [])
    in

    let body = Social_core.form_urlencode_kvs params in
    let headers = [
      ("Content-Type", "application/x-www-form-urlencoded");
      ("Authorization", Printf.sprintf "Bearer %s" access_token);
    ] in

    Config.Http.post ~headers ~body url
      (fun response ->
        update_rate_limits response;
        if response.status >= 200 && response.status < 300 then
          try
            let open Yojson.Basic.Util in
            let json = Yojson.Basic.from_string response.body in
            let comment_id = json |> member "id" |> to_string in
            on_result (Ok comment_id)
          with e ->
            on_result (Error (Error_types.Internal_error (Printf.sprintf "Failed to parse comment response: %s" (Printexc.to_string e))))
        else
          on_result (Error (api_error_of_response ~required_permissions:[manage_comments_permission] response)))
      (fun err -> on_result (Error (network_error_of_string err)))

  (** Post a comment using account credentials (auto-refreshes token)

      @param account_id Internal account identifier
      @param media_id The ID of the media to comment on
      @param message The comment text
      @param on_result Continuation receiving api_result with the new comment ID
  *)
  let post_comment_for_account ~account_id ~media_id ~message on_result =
    ensure_valid_token ~account_id
      (fun access_token ->
        post_comment ~media_id ~access_token ~message on_result)
      (fun err -> on_result (Error err))

  (** {1 Media Listing (H2)} *)

  (** Media item returned from the media listing endpoint *)
  type nonrec media_item = media_item = {
    id : string;
    caption : string option;
    timestamp : string option;
    media_type : string option;
    media_url : string option;
    thumbnail_url : string option;
    permalink : string option;
    media_product_type : string option;
  }

  (** List media for an Instagram user with cursor-based pagination.

      Returns a tuple of (media items, next cursor). The next cursor is [None]
      when there are no more pages.

      @param ig_user_id Instagram Business Account ID
      @param access_token Valid access token
      @param limit Maximum number of items per page (optional, API default applies)
      @param after Cursor for the next page (from a previous call's second tuple element)
      @param on_result Continuation receiving api_result with (media_item list * string option)
  *)
  let get_user_media ~ig_user_id ~access_token ?limit ?after on_result =
    let params = [
      ("fields", [Posts.list_fields]);
      ("access_token", [access_token]);
    ] @
    (match limit with
     | Some n -> [("limit", [string_of_int n])]
     | None -> []) @
    (match after with
     | Some c -> [("after", [c])]
     | None -> []) @
    (match compute_app_secret_proof ~access_token with
     | Some proof -> [("appsecret_proof", [proof])]
     | None -> [])
    in

    let query = Uri.encoded_of_query params in
    let url = Printf.sprintf "%s/%s/media?%s" graph_api_base ig_user_id query in

    let headers = [
      ("Authorization", Printf.sprintf "Bearer %s" access_token);
    ] in

    Config.Http.get ~headers url
      (fun response ->
        update_rate_limits response;
        if response.status >= 200 && response.status < 300 then
          try
            let open Yojson.Basic.Util in
            let json = Yojson.Basic.from_string response.body in
            let data = json |> member "data" |> to_list in
            let items = List.map (fun item ->
              {
                id = item |> member "id" |> to_string;
                caption = item |> member "caption" |> to_string_option;
                timestamp = item |> member "timestamp" |> to_string_option;
                media_type = item |> member "media_type" |> to_string_option;
                media_url = item |> member "media_url" |> to_string_option;
                thumbnail_url = item |> member "thumbnail_url" |> to_string_option;
                permalink = item |> member "permalink" |> to_string_option;
                media_product_type = item |> member "media_product_type" |> to_string_option;
              }
            ) data in
            let next_cursor =
              try Some (json |> member "paging" |> member "cursors" |> member "after" |> to_string)
              with _ -> None
            in
            on_result (Ok (items, next_cursor))
          with e ->
            on_result (Error (Error_types.Internal_error (Printf.sprintf "Failed to parse media listing response: %s" (Printexc.to_string e))))
        else
          on_result (Error (api_error_of_response response)))
      (fun err -> on_result (Error (network_error_of_string err)))

  (** List media for an account (auto-refreshes token)

      @param account_id Internal account identifier
      @param limit Maximum number of items per page (optional)
      @param after Cursor for the next page (optional)
      @param on_result Continuation receiving api_result with (media_item list * string option)
  *)
  let get_user_media_for_account ~account_id ?limit ?after on_result =
    ensure_valid_token ~account_id
      (fun access_token ->
        Config.get_ig_user_id ~account_id
          (fun ig_user_id ->
            get_user_media ~ig_user_id ~access_token ?limit ?after on_result)
          (fun err ->
            on_result (Error (Error_types.Network_error (Error_types.Connection_failed err)))))
      (fun err -> on_result (Error err))

  (** {1 Media Deletion (H3)} *)

  (** Delete a media object

      @param media_id The ID of the media to delete
      @param access_token Valid access token
      @param on_result Continuation receiving api_result with success boolean
  *)
  let delete_media ~media_id ~access_token on_result =
    let proof_params = match compute_app_secret_proof ~access_token with
      | Some proof -> [("appsecret_proof", [proof])]
      | None -> []
    in
    let query = Uri.encoded_of_query proof_params in
    let base_url = Printf.sprintf "%s/%s" graph_api_base media_id in
    let url = if query = "" then base_url else Printf.sprintf "%s?%s" base_url query in

    let headers = [
      ("Authorization", Printf.sprintf "Bearer %s" access_token);
    ] in

    Config.Http.delete ~headers url
      (fun response ->
        update_rate_limits response;
        if response.status >= 200 && response.status < 300 then
          try
            let open Yojson.Basic.Util in
            let json = Yojson.Basic.from_string response.body in
            let success = json |> member "success" |> to_bool in
            on_result (Ok success)
          with _ ->
            (* If parsing fails but status is 2xx, treat as success *)
            on_result (Ok true)
        else
          on_result (Error (api_error_of_response response)))
      (fun err -> on_result (Error (network_error_of_string err)))

  (** Delete a media object using account credentials (auto-refreshes token)

      @param account_id Internal account identifier
      @param media_id The ID of the media to delete
      @param on_result Continuation receiving api_result with success boolean
  *)
  let delete_media_for_account ~account_id ~media_id on_result =
    ensure_valid_token ~account_id
      (fun access_token ->
        delete_media ~media_id ~access_token on_result)
      (fun err -> on_result (Error err))

  (** Permalink of a media object by id: [GET /{media_id}?fields=permalink].
      [Ok None] when Meta returns no permalink for the object.

      @param media_id The ID of the media (post, reel, story, carousel)
      @param access_token Valid access token *)
  let get_permalink ~media_id ~access_token on_result =
    let proof_params = match compute_app_secret_proof ~access_token with
      | Some proof -> [("appsecret_proof", [proof])]
      | None -> []
    in
    let query = Uri.encoded_of_query ([("fields", ["permalink"])] @ proof_params) in
    let url = Printf.sprintf "%s/%s?%s" graph_api_base media_id query in
    let headers = [
      ("Authorization", Printf.sprintf "Bearer %s" access_token);
    ] in
    Config.Http.get ~headers url
      (fun response ->
        update_rate_limits response;
        if response.status >= 200 && response.status < 300 then
          match parse_permalink_response response.body with
          | Ok permalink -> on_result (Ok permalink)
          | Error msg ->
              on_result (Error (Error_types.Internal_error
                (Printf.sprintf "Failed to parse permalink response: %s" msg)))
        else
          on_result (Error (api_error_of_response response)))
      (fun err -> on_result (Error (network_error_of_string err)))

  (** {!get_permalink} using account credentials (auto-refreshes token) *)
  let get_permalink_for_account ~account_id ~media_id on_result =
    ensure_valid_token ~account_id
      (fun access_token -> get_permalink ~media_id ~access_token on_result)
      (fun err -> on_result (Error err))

  (** {1 Comment moderation} *)

  let invalid_input message =
    Error_types.Validation_error [ Error_types.Invalid_url message ]

  let parse_failure what msg =
    Error_types.Internal_error (Printf.sprintf "Failed to parse %s response: %s" what msg)

  let with_proof ~access_token params =
    params
    @ (match compute_app_secret_proof ~access_token with
       | Some proof -> [ ("appsecret_proof", [ proof ]) ]
       | None -> [])

  let bearer access_token = [ ("Authorization", Printf.sprintf "Bearer %s" access_token) ]

  (* GET an absolute URL: the token goes in the Authorization header, the
     app secret proof (if configured) into the query. [http_error] builds
     the error of a non-2xx answer, [network_error] the error of a request
     that got no answer; the detail-preserving operations pass
     {!detailed_response_error} and {!detailed_transport_failure}, every
     other GET the legacy typed error. *)
  let get_comment_json_with_error ~http_error ~network_error
      ?(required_permissions = [manage_comments_permission])
      ~uri ~access_token on_result =
    let uri = Uri.add_query_params uri (with_proof ~access_token []) in
    Config.Http.get ~headers:(bearer access_token) (Uri.to_string uri)
      (fun response ->
        update_rate_limits response;
        if response.status >= 200 && response.status < 300 then on_result (Ok response)
        else on_result (Error (http_error ~required_permissions response)))
      (fun err -> on_result (Error (network_error err)))

  let get_comment_json ?(required_permissions = [manage_comments_permission])
      ~uri ~access_token on_result =
    get_comment_json_with_error ~required_permissions ~uri ~access_token
      ~http_error:(fun ~required_permissions response ->
        api_error_of_response ~required_permissions response)
      ~network_error:(fun err -> network_error_of_string (redact_transport_error err))
      on_result

  let post_comment_form_with_error ~http_error ~network_error ~path ~access_token ~params
      ~required_permissions on_result =
    let proof =
      match compute_app_secret_proof ~access_token with
      | Some proof -> [ ("appsecret_proof", proof) ]
      | None -> []
    in
    let body = Social_core.form_urlencode_kvs (params @ proof) in
    let headers =
      ("Content-Type", "application/x-www-form-urlencoded") :: bearer access_token
    in
    Config.Http.post ~headers ~body (Printf.sprintf "%s/%s" graph_api_base path)
      (fun response ->
        update_rate_limits response;
        if response.status >= 200 && response.status < 300 then on_result (Ok response)
        else on_result (Error (http_error ~required_permissions response)))
      (fun err -> on_result (Error (network_error err)))

  let post_comment_form ~path ~access_token ~params on_result =
    post_comment_form_with_error ~path ~access_token ~params
      ~required_permissions:[ manage_comments_permission ]
      ~http_error:(fun ~required_permissions response ->
        api_error_of_response ~required_permissions response)
      ~network_error:(fun err -> network_error_of_string (redact_transport_error err))
      on_result

  (* Instagram answers hide and delete with {"success": true|false}. *)
  let expect_success ~what (response : Social_core.response) =
    match Yojson.Basic.from_string response.body with
    | `Assoc fields -> (
        match List.assoc_opt "success" fields with
        | Some (`Bool true) -> Ok ()
        | Some (`Bool false) ->
            Error
              (Error_types.Api_error
                 { status_code = response.status;
                   message = Printf.sprintf "Instagram did not %s" what;
                   platform = Platform_types.Instagram;
                   raw_response = Some response.body;
                   request_id = None })
        | Some _ | None -> Error (parse_failure what "no success flag"))
    | `Null | `Bool _ | `Int _ | `Float _ | `String _ | `List _ ->
        Error (parse_failure what "expected a JSON object")
    | exception Yojson.Json_error msg -> Error (parse_failure what msg)

  let require_id ~name id on_result k =
    if String.trim id = "" then
      on_result (Error (invalid_input (name ^ " must not be empty")))
    else k (Uri.pct_encode (String.trim id))

  (* Page URL of a comment edge: a checked [Page_url] as Meta returned it, or
     the request rebuilt from the id, fields and options. *)
  let comment_edge_uri ~edge ~id_name ~id ~fields ~limit position =
    match (position : Social_meta_graph_paging.position) with
    | Page_url url ->
        Social_meta_graph_paging.resolve_page_url ~allowed_hosts:paging_url_hosts ~edge url
        |> Result.map_error invalid_input
    | First | After _ | Before _ ->
        if String.trim id = "" then Error (invalid_input (id_name ^ " must not be empty"))
        else
          let params =
            [ ("fields", [ fields ]) ]
            @ (match limit with
               | Some n -> [ ("limit", [ string_of_int (max 1 (min 50 n)) ]) ]
               | None -> [])
            @ Social_meta_graph_paging.cursor_query position
          in
          Ok
            (Uri.of_string
               (Printf.sprintf "%s/%s/%s?%s" graph_api_base
                  (Uri.pct_encode (String.trim id)) edge (Uri.encoded_of_query params)))

  (* [refused] lifts the error of a request the SDK would not send (an empty
     id, a [Page_url] on another host or edge) into the operation's error
     type. *)
  let get_comment_edge_page_with_error ~http_error ~network_error ~malformed ~refused
      ~edge ~id_name ~id ~fields ~access_token ~limit position on_result =
    match comment_edge_uri ~edge ~id_name ~id ~fields ~limit position with
    | Error err -> on_result (Error (refused err))
    | Ok uri ->
        get_comment_json_with_error ~http_error ~network_error ~uri ~access_token
          (function
            | Error err -> on_result (Error err)
            | Ok response -> (
                match
                  Social_meta_graph_paging.of_body ~item:Comments.parse_comment response.body
                with
                | Ok page -> on_result (Ok page)
                | Error msg -> on_result (Error (malformed ~status_code:response.status msg))))

  let get_comment_edge_page ~edge ~id_name ~id ~fields ~access_token ~limit
      position on_result =
    get_comment_edge_page_with_error ~edge ~id_name ~id ~fields ~access_token ~limit
      ~http_error:(fun ~required_permissions response ->
        api_error_of_response ~required_permissions response)
      ~network_error:(fun err -> network_error_of_string (redact_transport_error err))
      ~malformed:(fun ~status_code:_ msg -> parse_failure edge msg)
      ~refused:Fun.id
      position on_result

  (** Token-based [GET /{ig-user-id}/media]. [fields] must include [id] and
      defaults to {!Posts.list_fields}. See {!Posts} for the documented
      response and paging contract. *)
  let get_user_media_page ~ig_user_id ~access_token ?(fields = Posts.list_fields)
      ?(position = Social_meta_graph_paging.First) ?limit on_result =
    match
      comment_edge_uri ~edge:"media" ~id_name:"ig_user_id" ~id:ig_user_id ~fields
        ~limit position
    with
    | Error err -> on_result (Error err)
    | Ok uri ->
        get_comment_json ~required_permissions:[ "instagram_business_basic" ]
          ~uri ~access_token (function
          | Error err -> on_result (Error err)
          | Ok response -> (
              let item json =
                match Posts.of_json json with
                | Ok post -> post
                | Error message -> failwith message
              in
              match Social_meta_graph_paging.of_body ~item response.body with
              | Ok page -> on_result (Ok page)
              | Error message -> on_result (Error (parse_failure "media" message))
              ))

  (** {!get_user_media_page} retaining Graph failure diagnostics: a non-2xx
      answer becomes a [Social_meta_graph_error.Http_failure] envelope, a 2xx
      body the reader cannot parse a [Malformed_response] that keeps the
      status, and a paging URL on another host or edge a
      [Validation_failure] that sends no request. *)
  let get_user_media_page_detailed ~ig_user_id ~access_token ?(fields = Posts.list_fields)
      ?(position = Social_meta_graph_paging.First) ?limit on_result =
    match
      comment_edge_uri ~edge:"media" ~id_name:"ig_user_id" ~id:ig_user_id ~fields
        ~limit position
    with
    | Error err ->
        on_result (Error (Social_meta_graph_error.Validation_failure err))
    | Ok uri ->
        get_comment_json_with_error
          ~required_permissions:[ "instagram_business_basic" ]
          ~http_error:detailed_response_error
          ~network_error:detailed_transport_failure
          ~uri ~access_token
          (function
            | Error err -> on_result (Error err)
            | Ok response -> (
                let item json =
                  match Posts.of_json json with
                  | Ok post -> post
                  | Error message -> failwith message
                in
                match Social_meta_graph_paging.of_body ~item response.body with
                | Ok page -> on_result (Ok page)
                | Error message ->
                    on_result
                      (Error
                         (Social_meta_graph_error.Malformed_response
                            {
                              status_code = response.status;
                              message =
                                redact_transport_error
                                  ("Failed to parse media response: " ^ message);
                            }))
                ))

  (** One page of top-level comments on a media object
      ([GET /{media_id}/comments]), newest first, each with the first page of
      its replies ([replies.limit(replies_limit)], default 50).

      [limit] is clamped to 1..50 (Instagram returns at most 50).
      [position] takes a cursor or a [paging.next] URL on
      [graph.instagram.com] (see {!Social_meta_graph_paging}); with [Page_url] the
      other options come from the URL. Further replies of a comment:
      {!get_comment_replies_page} with [~comment_id] and the cursor or
      [next_url] of its [replies] page.

      @see <https://developers.facebook.com/docs/instagram-platform/instagram-graph-api/reference/ig-media/comments>
      @see <https://developers.facebook.com/docs/instagram-platform/comment-moderation> *)
  let get_comments_page ~media_id ~access_token ?(replies_limit = 50)
      ?(position = Social_meta_graph_paging.First) ?limit on_result =
    get_comment_edge_page ~edge:"comments" ~id_name:"media_id" ~id:media_id
      ~fields:(Comments.comment_fields ~replies_limit:(max 1 replies_limit))
      ~access_token ~limit position on_result

  (** {!get_comments_page} retaining Graph failure diagnostics, as
      {!get_user_media_page_detailed}. *)
  let get_comments_page_detailed ~media_id ~access_token ?(replies_limit = 50)
      ?(position = Social_meta_graph_paging.First) ?limit on_result =
    get_comment_edge_page_with_error
      ~http_error:detailed_response_error
      ~network_error:detailed_transport_failure
      ~malformed:(fun ~status_code message ->
        Social_meta_graph_error.Malformed_response
          {
            status_code;
            message =
              redact_transport_error ("Failed to parse comments response: " ^ message);
          })
      ~refused:(fun err -> Social_meta_graph_error.Validation_failure err)
      ~edge:"comments" ~id_name:"media_id" ~id:media_id
      ~fields:(Comments.comment_fields ~replies_limit:(max 1 replies_limit))
      ~access_token ~limit position on_result

  (** One page of replies to a top-level comment
      ([GET /{comment_id}/replies], fields {!Comments.reply_fields}).
      [limit] and [position] as {!get_comments_page}; a [replies.paging.next]
      URL from {!get_comments_page} is accepted as [Page_url].

      @see <https://developers.facebook.com/docs/instagram-platform/instagram-graph-api/reference/ig-comment/replies> *)
  let get_comment_replies_page ~comment_id ~access_token
      ?(position = Social_meta_graph_paging.First) ?limit on_result =
    get_comment_edge_page ~edge:"replies" ~id_name:"comment_id" ~id:comment_id
      ~fields:Comments.reply_fields ~access_token ~limit position on_result

  (** {!get_comment_replies_page} retaining Graph failure diagnostics, as
      {!get_user_media_page_detailed}. *)
  let get_comment_replies_page_detailed ~comment_id ~access_token
      ?(position = Social_meta_graph_paging.First) ?limit on_result =
    get_comment_edge_page_with_error
      ~http_error:detailed_response_error
      ~network_error:detailed_transport_failure
      ~malformed:(fun ~status_code message ->
        Social_meta_graph_error.Malformed_response
          {
            status_code;
            message =
              redact_transport_error ("Failed to parse replies response: " ^ message);
          })
      ~refused:(fun err -> Social_meta_graph_error.Validation_failure err)
      ~edge:"replies" ~id_name:"comment_id" ~id:comment_id
      ~fields:Comments.reply_fields ~access_token ~limit position on_result

  (* The id of a created reply, as the reason it could not be read. *)
  let parse_reply_id body =
    match Yojson.Basic.from_string body with
    | `Assoc fields -> (
        match List.assoc_opt "id" fields with
        | Some (`String id) -> Stdlib.Ok id
        | Some _ | None -> Stdlib.Error "no id")
    | `Null | `Bool _ | `Int _ | `Float _ | `String _ | `List _ ->
        Stdlib.Error "expected a JSON object"
    | exception Yojson.Json_error message -> Stdlib.Error message

  (** Reply to a top-level comment ([POST /{comment_id}/replies] with
      [message]); returns the new comment's id. Instagram adds a reply to a
      reply to the top-level comment and rejects replies to hidden comments.

      @see <https://developers.facebook.com/docs/instagram-platform/instagram-graph-api/reference/ig-comment/replies> *)
  let reply_to_comment ~comment_id ~access_token ~message on_result =
    require_id ~name:"comment_id" comment_id on_result (fun comment_id ->
        post_comment_form ~path:(comment_id ^ "/replies") ~access_token
          ~params:[ ("message", message) ]
          (function
            | Error err -> on_result (Error err)
            | Ok response -> (
                match parse_reply_id response.body with
                | Stdlib.Ok id -> on_result (Ok id)
                | Stdlib.Error msg ->
                    on_result (Error (parse_failure "reply" msg)))))

  (** {!reply_to_comment} retaining Graph failure diagnostics: a non-2xx
      answer becomes a [Social_meta_graph_error.Http_failure] envelope with
      token-like text redacted, an empty id a [Validation_failure], and a 2xx
      body without the created id a [Malformed_response] that keeps the
      status. *)
  let reply_to_comment_detailed ~comment_id ~access_token ~message on_result =
    if String.trim comment_id = "" then
      on_result
        (Error
           (Social_meta_graph_error.Validation_failure
              (invalid_input "comment_id must not be empty")))
    else
      let comment_id = Uri.pct_encode (String.trim comment_id) in
      post_comment_form_with_error ~path:(comment_id ^ "/replies") ~access_token
        ~params:[ ("message", message) ]
        ~required_permissions:[ manage_comments_permission ]
        ~http_error:detailed_response_error
        ~network_error:detailed_transport_failure
        (function
          | Error err -> on_result (Error err)
          | Ok response -> (
              match parse_reply_id response.body with
              | Stdlib.Ok id -> on_result (Ok id)
              | Stdlib.Error msg ->
                  on_result
                    (Error
                       (Social_meta_graph_error.Malformed_response
                          {
                            status_code = response.status;
                            message =
                              redact_transport_error
                                ("Failed to parse reply response: " ^ msg);
                          }))))

  (** {1 Direct messages}

      Instagram's Conversations and Send APIs, on the account's API host
      ([graph.instagram.com] for Instagram Login, [graph.facebook.com] for
      Unified Login), with [instagram_business_manage_messages] /
      [instagram_manage_messages]. Shapes: {!Social_meta_messaging}. *)

  (** Most bytes of UTF-8 text Instagram accepts in one message. *)
  let max_message_bytes = 1000

  let conversations_page_uri ~ig_user_id ~messages_limit ~limit position =
    match (position : Social_meta_graph_paging.position) with
    | Page_url url ->
        Social_meta_graph_paging.resolve_page_url ~allowed_hosts:paging_url_hosts
          ~edge:"conversations" url
        |> Result.map_error invalid_input
    | First | After _ | Before _ ->
        if String.trim ig_user_id = "" then
          Error (invalid_input "ig_user_id must not be empty")
        else
          let params =
            [
              ("platform", [ Social_meta_messaging.string_of_inbox Social_meta_messaging.Instagram ]);
              ("fields", [ Social_meta_messaging.conversation_fields ~messages_limit ]);
            ]
            @ (match limit with
               | Some n -> [ ("limit", [ string_of_int (max 1 (min 50 n)) ]) ]
               | None -> [])
            @ Social_meta_graph_paging.cursor_query position
          in
          Ok
            (Uri.of_string
               (Printf.sprintf "%s/%s/conversations?%s" graph_api_base
                  (Uri.pct_encode (String.trim ig_user_id))
                  (Uri.encoded_of_query params)))

  (** One page of the account's conversations
      ([GET /{ig_user_id}/conversations?platform=instagram]), newest first by
      [updated_time], each with its newest [messages_limit] messages (default
      and most {!Social_meta_messaging.max_readable_messages}: Meta returns
      details for the 20 most recent messages only). Failures keep Graph
      diagnostics like {!get_user_media_page_detailed}; a paging URL on
      another host or edge is a [Validation_failure] and sends no request.

      @see <https://developers.facebook.com/documentation/instagram-platform/instagram-api-with-instagram-login/conversations-api> *)
  let get_conversations_page_detailed ~ig_user_id ~access_token
      ?(messages_limit = Social_meta_messaging.max_readable_messages)
      ?(position = Social_meta_graph_paging.First) ?limit on_result =
    match conversations_page_uri ~ig_user_id ~messages_limit ~limit position with
    | Error err -> on_result (Error (Social_meta_graph_error.Validation_failure err))
    | Ok uri ->
        get_comment_json_with_error
          ~required_permissions:[ manage_messages_permission ]
          ~http_error:detailed_response_error
          ~network_error:detailed_transport_failure
          ~uri ~access_token
          (function
            | Error err -> on_result (Error err)
            | Ok response -> (
                match
                  Social_meta_graph_paging.of_body
                    ~item:Social_meta_messaging.parse_conversation response.body
                with
                | Ok page -> on_result (Ok page)
                | Error message ->
                    on_result
                      (Error
                         (Social_meta_graph_error.Malformed_response
                            {
                              status_code = response.status;
                              message =
                                redact_transport_error
                                  ("Failed to parse conversations response: " ^ message);
                            }))))

  (** Send a text message to the person [recipient_id] (their
      Instagram-scoped id) from the account
      ([POST /{ig_user_id}/messages]); returns the new message's id. Only
      after the person wrote first, inside the messaging window
      ({!Social_meta_messaging.messaging_type}). An empty text or one longer
      than {!max_message_bytes} is a [Validation_failure] and sends nothing.

      @see <https://developers.facebook.com/documentation/instagram-platform/instagram-api-with-instagram-login/messaging-api> *)
  let send_message_detailed ~ig_user_id ~access_token ~recipient_id ~text
      ~messaging_type on_result =
    let refuse message =
      on_result (Error (Social_meta_graph_error.Validation_failure (invalid_input message)))
    in
    if String.trim ig_user_id = "" then refuse "ig_user_id must not be empty"
    else if String.trim recipient_id = "" then refuse "recipient_id must not be empty"
    else if String.trim text = "" then refuse "message text must not be empty"
    else if String.length text > max_message_bytes then
      refuse (Printf.sprintf "message text is longer than %d bytes" max_message_bytes)
    else
      post_comment_form_with_error
        ~path:(Uri.pct_encode (String.trim ig_user_id) ^ "/messages")
        ~access_token
        ~params:
          (Social_meta_messaging.send_params ~recipient_id:(String.trim recipient_id)
             ~text messaging_type)
        ~required_permissions:[ manage_messages_permission ]
        ~http_error:detailed_response_error
        ~network_error:detailed_transport_failure
        (function
          | Error err -> on_result (Error err)
          | Ok response -> (
              match Social_meta_messaging.parse_send_response response.body with
              | Stdlib.Ok id -> on_result (Ok id)
              | Stdlib.Error msg ->
                  on_result
                    (Error
                       (Social_meta_graph_error.Malformed_response
                          {
                            status_code = response.status;
                            message =
                              redact_transport_error
                                ("Failed to parse send response: " ^ msg);
                          }))))

  (** Hide ([hidden:true]) or unhide a comment on the account's media
      ([POST /{comment_id}] with [hide]). Not supported on live video.

      @see <https://developers.facebook.com/docs/instagram-platform/instagram-graph-api/reference/ig-comment> *)
  let set_comment_hidden ~comment_id ~access_token ~hidden on_result =
    require_id ~name:"comment_id" comment_id on_result (fun comment_id ->
        post_comment_form ~path:comment_id ~access_token
          ~params:[ ("hide", string_of_bool hidden) ]
          (function
            | Error err -> on_result (Error err)
            | Ok response ->
                on_result
                  (expect_success
                     ~what:(if hidden then "hide the comment" else "unhide the comment")
                     response)))

  (** Delete a comment on the account's media ([DELETE /{comment_id}]). Not
      supported on live video.

      @see <https://developers.facebook.com/docs/instagram-platform/instagram-graph-api/reference/ig-comment> *)
  let delete_comment ~comment_id ~access_token on_result =
    require_id ~name:"comment_id" comment_id on_result (fun comment_id ->
        let uri =
          Uri.add_query_params
            (Uri.of_string (Printf.sprintf "%s/%s" graph_api_base comment_id))
            (with_proof ~access_token [])
        in
        Config.Http.delete ~headers:(bearer access_token) (Uri.to_string uri)
          (fun response ->
            update_rate_limits response;
            if response.status >= 200 && response.status < 300 then
              on_result (expect_success ~what:"delete the comment" response)
            else on_result (Error (api_error_of_response ~required_permissions:[manage_comments_permission] response)))
          (fun err -> on_result (Error (network_error_of_string (redact_transport_error err)))))

  let with_account_token ~account_id on_result k =
    ensure_valid_token ~account_id k (fun err -> on_result (Error err))

  (** {!get_comments_page} using account credentials (auto-refreshes token) *)
  let get_comments_page_for_account ~account_id ~media_id ?replies_limit ?position
      ?limit on_result =
    with_account_token ~account_id on_result (fun access_token ->
        get_comments_page ~media_id ~access_token ?replies_limit ?position ?limit
          on_result)

  (** {!get_comment_replies_page} using account credentials *)
  let get_comment_replies_page_for_account ~account_id ~comment_id ?position ?limit
      on_result =
    with_account_token ~account_id on_result (fun access_token ->
        get_comment_replies_page ~comment_id ~access_token ?position ?limit on_result)

  (** {!reply_to_comment} using account credentials *)
  let reply_to_comment_for_account ~account_id ~comment_id ~message on_result =
    with_account_token ~account_id on_result (fun access_token ->
        reply_to_comment ~comment_id ~access_token ~message on_result)

  (** {!set_comment_hidden} using account credentials *)
  let set_comment_hidden_for_account ~account_id ~comment_id ~hidden on_result =
    with_account_token ~account_id on_result (fun access_token ->
        set_comment_hidden ~comment_id ~access_token ~hidden on_result)

  (** {!delete_comment} using account credentials *)
  let delete_comment_for_account ~account_id ~comment_id on_result =
    with_account_token ~account_id on_result (fun access_token ->
        delete_comment ~comment_id ~access_token on_result)

  (** Post Reel (short-form video) *)
  (* One attempt at a Reel: container, poll, publish. The error keeps the
     container's raw status text so [post_reel] can recognise Instagram's
     silent-video rejection of attached audio. *)
  let publish_reel_once ~access_token ~ig_user_id ~text ~video_url ~alt_text
      ~collaborators ?location_id ?share_to_feed ?cover_url ?thumb_offset
      ?audio_name ?audio on_result =
    create_video_container ~ig_user_id ~access_token ~video_url
      ~caption:text ~alt_text ~media_type:"REELS" ~is_carousel_item:false
      ~collaborators ?location_id
      ?share_to_feed ?cover_url ?thumb_offset ?audio_name ?audio
      (function
        | Ok container_id ->
            poll_container_status ~container_id ~access_token ~ig_user_id
              ~attempt:1 ~max_attempts:10
              (fun media_id -> on_result (Ok media_id))
              (fun err -> on_result (Error (`Container err)))
        | Error e -> on_result (Error (`Create e)))

  (* The text to look for Instagram's error code in: the container status,
     or the raw Graph body of a refused container (the message alone loses
     the subcode). *)
  let reel_failure_text = function
    | `Container text -> text
    | `Create (Error_types.Api_error { raw_response = Some body; _ }) -> body
    | `Create e -> Error_types.error_to_string e

  let reel_outcome = function
    | Ok media_id -> Error_types.Success media_id
    | Error (`Container err) -> Error_types.Failure (Error_types.Internal_error err)
    | Error (`Create e) -> Error_types.Failure e

  (** Publish a Reel. [audio] attaches Instagram audio
      ({!Audio.configuration}); it is refused on [Instagram_login], where
      Meta does not support it. When Instagram rejects the audio because
      the video has no sound track (error 2207082) and the video's own
      volume was not already 0, the Reel is retried once with
      [video_volume = 0]: a silent video loses nothing by being muted. *)
  let post_reel ~account_id ~text ~video_url ?video_info ?(alt_text=None) ?(share_to_feed=None) ?(cover_url=None) ?(thumb_offset=None) ?(audio_name=None) ?(collaborators=[]) ?location_id ?audio on_result =
    (* Validate caption *)
    match validate_post ~text ~media_count:1 () with
    | Error errs -> on_result (Error_types.Failure (Error_types.Validation_error errs))
    | Ok () ->
        (match validate_media ~media_urls:[video_url] with
         | Error errs -> on_result (Error_types.Failure (Error_types.Validation_error errs))
         | Ok () ->
             (* Reject only if the media is clearly an image: declared as
                one in [video_info], or with an image extension. Unknown
                extensions (e.g. presigned S3 URLs) are accepted because the
                caller already validated the video format via MIME type. *)
             match classify_media video_info video_url, api, audio with
             | `Image, _, _ ->
                 on_result (Error_types.Failure (Error_types.Validation_error [Error_types.Media_unsupported_format "Instagram Reels require a video, not an image"]))
             | `Unsupported ext, _, _ ->
                 on_result (Error_types.Failure (Error_types.Validation_error [Error_types.Media_unsupported_format (Printf.sprintf "Unsupported media format '%s': %s" ext video_url)]))
             | (`Video | `Unknown), Api.Instagram_login, Some _ ->
                 on_result (Error_types.Failure (Error_types.Validation_error [Error_types.Media_unsupported_format "Instagram audio needs the Instagram API with Unified Login; this account is connected with Instagram Login"]))
             | (`Video | `Unknown), (Api.Instagram_login | Api.Unified_login), _ ->
                 ensure_valid_token ~account_id
                   (fun access_token ->
                     Config.get_ig_user_id ~account_id
                       (fun ig_user_id ->
                         let attempt ?audio k =
                           publish_reel_once ~access_token ~ig_user_id ~text ~video_url
                             ~alt_text ~collaborators ?location_id
                             ?share_to_feed ?cover_url ?thumb_offset ?audio_name ?audio k
                         in
                         attempt ?audio (function
                           | Error failure
                             when (match audio with
                                   | Some config -> Audio.video_audible config
                                   | None -> false)
                                  && Audio.is_silent_video_rejection (reel_failure_text failure) ->
                               let muted = Option.map Audio.mute_video audio in
                               attempt ?audio:muted (fun result -> on_result (reel_outcome result))
                           | result -> on_result (reel_outcome result)))
                       (fun err -> on_result (Error_types.Failure
                         (Error_types.Internal_error err))))
                   (fun err -> on_result (Error_types.Failure err)))

  (** {1 Instagram Audio} *)

  (** Search audio for Reels: [GET /ig_audio]. An empty [query] returns
      trending audio. Unified Login only; on Instagram Login the result is
      an error without a request. *)
  let search_audio ~ig_user_id ~access_token ~audio_type ?query on_result =
    match api with
    | Api.Instagram_login ->
        on_result (Error (Error_types.Internal_error "Instagram audio search needs the Instagram API with Unified Login"))
    | Api.Unified_login ->
        let params =
          Audio.search_params ~ig_user_id ~audio_type ~query
          @ (match compute_app_secret_proof ~access_token with
             | Some proof -> [ ("appsecret_proof", [ proof ]) ]
             | None -> [])
        in
        let url = Printf.sprintf "%s/ig_audio?%s" graph_api_base (Uri.encoded_of_query params) in
        Config.Http.get ~headers:[ ("Authorization", "Bearer " ^ access_token) ] url
          (fun response ->
            update_rate_limits response;
            if response.status >= 200 && response.status < 300 then
              match Audio.parse_search_response ~requested:audio_type response.body with
              | Ok tracks -> on_result (Ok tracks)
              | Error message -> on_result (Error (Error_types.Internal_error message))
            else on_result (Error (api_error_of_response response)))
          (fun err -> on_result (Error (network_error_of_string err)))

  (** {!search_audio} with the account's stored token and IG user id. *)
  let search_audio_for_account ~account_id ~audio_type ?query on_result =
    ensure_valid_token ~account_id
      (fun access_token ->
        Config.get_ig_user_id ~account_id
          (fun ig_user_id -> search_audio ~ig_user_id ~access_token ~audio_type ?query on_result)
          (fun err -> on_result (Error (Error_types.Internal_error err))))
      (fun err -> on_result (Error err))

  (** {1 Instagram Stories} *)

  (** Create story container for image *)
  let create_story_image_container ~ig_user_id ~access_token ~image_url ?alt_text ?(user_tags=[]) on_result =
    let url = Printf.sprintf "%s/%s/media" graph_api_base ig_user_id in

    let params = [
      ("media_type", "STORIES");
      ("image_url", image_url);
    ] @
    (match alt_text with
     | Some alt when String.length alt > 0 ->
         [("custom_accessibility_caption", alt)]
     | _ -> [])
    @
    story_user_tag_params user_tags
    @
    (match compute_app_secret_proof ~access_token with
     | Some proof -> [("appsecret_proof", proof)]
     | None -> [])
    in

    let body = Social_core.form_urlencode_kvs params in
    let headers = [
      ("Content-Type", "application/x-www-form-urlencoded");
      ("Authorization", Printf.sprintf "Bearer %s" access_token);
    ] in

    Config.Http.post ~headers ~body url
      (fun response ->
        update_rate_limits response;
        if response.status >= 200 && response.status < 300 then
          try
            let open Yojson.Basic.Util in
            let json = Yojson.Basic.from_string response.body in
            let container_id = json |> member "id" |> to_string in
            on_result (Ok container_id)
          with e ->
            on_result (Error (Error_types.Internal_error (Printf.sprintf "Failed to parse story container response: %s" (Printexc.to_string e))))
        else
          on_result (Error (api_error_of_response response)))
      (fun err -> on_result (Error (network_error_of_string err)))

  (** Create story container for video *)
  let create_story_video_container ~ig_user_id ~access_token ~video_url ?alt_text ?(user_tags=[]) on_result =
    let url = Printf.sprintf "%s/%s/media" graph_api_base ig_user_id in

    let params = [
      ("media_type", "STORIES");
      ("video_url", video_url);
    ] @
    (match alt_text with
     | Some alt when String.length alt > 0 ->
         [("custom_accessibility_caption", alt)]
     | _ -> [])
    @
    story_user_tag_params user_tags
    @
    (match compute_app_secret_proof ~access_token with
     | Some proof -> [("appsecret_proof", proof)]
     | None -> [])
    in

    let body = Social_core.form_urlencode_kvs params in
    let headers = [
      ("Content-Type", "application/x-www-form-urlencoded");
      ("Authorization", Printf.sprintf "Bearer %s" access_token);
    ] in

    Config.Http.post ~headers ~body url
      (fun response ->
        update_rate_limits response;
        if response.status >= 200 && response.status < 300 then
          try
            let open Yojson.Basic.Util in
            let json = Yojson.Basic.from_string response.body in
            let container_id = json |> member "id" |> to_string in
            on_result (Ok container_id)
          with e ->
            on_result (Error (Error_types.Internal_error (Printf.sprintf "Failed to parse story video container response: %s" (Printexc.to_string e))))
        else
          on_result (Error (api_error_of_response response)))
      (fun err -> on_result (Error (network_error_of_string err)))

  (** Post image story to Instagram *)
  let post_story_image ~account_id ~image_url ?alt_text ?user_tags on_result =
    ensure_valid_token ~account_id
      (fun access_token ->
        Config.get_ig_user_id ~account_id
          (fun ig_user_id ->
            create_story_image_container ~ig_user_id ~access_token ~image_url ?alt_text ?user_tags
              (function
                | Ok container_id ->
                    poll_container_status ~container_id ~access_token ~ig_user_id
                      ~attempt:1 ~max_attempts:10
                      (fun media_id -> on_result (Error_types.Success media_id))
                      (fun err -> on_result (Error_types.Failure
                        (Error_types.Internal_error err)))
                | Error e -> on_result (Error_types.Failure e)))
          (fun err -> on_result (Error_types.Failure
            (Error_types.Internal_error err))))
      (fun err -> on_result (Error_types.Failure err))

  (** Post video story to Instagram *)
  let post_story_video ~account_id ~video_url ?alt_text ?user_tags on_result =
    ensure_valid_token ~account_id
      (fun access_token ->
        Config.get_ig_user_id ~account_id
          (fun ig_user_id ->
            create_story_video_container ~ig_user_id ~access_token ~video_url ?alt_text ?user_tags
              (function
                | Ok container_id ->
                    poll_container_status ~container_id ~access_token ~ig_user_id
                      ~attempt:1 ~max_attempts:10
                      (fun media_id -> on_result (Error_types.Success media_id))
                      (fun err -> on_result (Error_types.Failure
                        (Error_types.Internal_error err)))
                | Error e -> on_result (Error_types.Failure e)))
          (fun err -> on_result (Error_types.Failure
            (Error_types.Internal_error err))))
      (fun err -> on_result (Error_types.Failure err))

  (** Post story to Instagram. [media_info] declares what the media is
      ([Gif] is an image here); without it the kind comes from the URL's
      extension and a URL without a recognized one is posted as a video
      story, so an extensionless image needs a declared [Image]. *)
  let post_story ~account_id ~media_url ?media_info ?alt_text ?user_tags on_result =
    let url_lower = String.lowercase_ascii media_url in
    if not (String.starts_with ~prefix:"http://" url_lower || String.starts_with ~prefix:"https://" url_lower) then
      on_result (Error_types.Failure (Error_types.Validation_error [Error_types.Invalid_url media_url]))
    else
      match classify_media media_info media_url with
      | `Video -> post_story_video ~account_id ~video_url:media_url ?alt_text ?user_tags on_result
      | `Image -> post_story_image ~account_id ~image_url:media_url ?alt_text ?user_tags on_result
      | `Unsupported ext ->
          on_result (Error_types.Failure (Error_types.Validation_error [Error_types.Media_unsupported_format (Printf.sprintf "Unsupported media format '%s': %s" ext media_url)]))
      | `Unknown ->
          (* Unknown extension: default to video for stories since images
             always have recognizable extensions (.jpg/.png) *)
          post_story_video ~account_id ~video_url:media_url ?alt_text ?user_tags on_result

  (** Validate story media from its URL alone. {!post_story} does not
      call it; a caller that declares [?media_info] has no use for its
      extension check. *)
  let validate_story ~media_url =
    let url_lower = String.lowercase_ascii media_url in
    if not (String.starts_with ~prefix:"http://" url_lower || String.starts_with ~prefix:"https://" url_lower) then
      Error "Story media URL must be a publicly accessible HTTP(S) URL"
    else
      match classify_media_url media_url with
      | `Image | `Video | `Unknown -> Ok ()
      | `Unsupported ext -> Error (Printf.sprintf "Unsupported media format '%s'" ext)

  (** Post thread (Instagram doesn't support threads, posts only first item with warning) *)
  let post_thread ~account_id ~texts ~media_urls_per_post ?(alt_texts_per_post=[]) ?(media_info_per_post=[]) on_result =
    match Social_media_info.align_per_post ~media_urls_per_post media_info_per_post with
    | Error error -> on_result (Error_types.Failure (Error_types.Validation_error [ error ]))
    | Ok aligned_info_per_post ->
    if List.length texts = 0 then
      on_result (Error_types.Failure (Error_types.Validation_error [Error_types.Thread_empty]))
    else
      let first_text = List.hd texts in
      let first_media = if List.length media_urls_per_post > 0 then List.hd media_urls_per_post else [] in
      let first_alt_texts = if List.length alt_texts_per_post > 0 then List.hd alt_texts_per_post else [] in
      let first_media_info = match aligned_info_per_post with first :: _ -> first | [] -> [] in
      let total_posts = List.length texts in

      post_single ~account_id ~text:first_text ~media_urls:first_media ~alt_texts:first_alt_texts
        ~media_info:first_media_info
        (fun outcome ->
          match outcome with
          | Error_types.Success post_id ->
              let thread_result = {
                Error_types.posted_ids = [post_id];
                failed_at_index = None;
                total_requested = total_posts;
              } in
              if total_posts > 1 then
                on_result (Error_types.Partial_success {
                  result = thread_result;
                  warnings = [Error_types.Enrichment_skipped
                    "Instagram does not support threads - only the first post was published"];
                })
              else
                on_result (Error_types.Success thread_result)
          | Error_types.Partial_success { result = post_id; warnings } ->
              let thread_result = {
                Error_types.posted_ids = [post_id];
                failed_at_index = None;
                total_requested = total_posts;
              } in
              let all_warnings =
                if total_posts > 1 then
                  Error_types.Enrichment_skipped
                    "Instagram does not support threads - only the first post was published" :: warnings
                else warnings
              in
              on_result (Error_types.Partial_success { result = thread_result; warnings = all_warnings })
          | Error_types.Failure err ->
              on_result (Error_types.Failure err))

  (** OAuth authorization URL with [INSTAGRAM_APP_ID]. Builds it with the
      deprecated {!OAuth.get_authorization_url} ([params[scope]]), unchanged
      for existing callers; new code should call {!OAuth.authorize_url}. *)
  let get_oauth_url ~redirect_uri ~state ~scopes on_success on_error =
    let client_id = Config.get_env "INSTAGRAM_APP_ID" |> Option.value ~default:"" in

    if client_id = "" then
      on_error "Instagram App ID not configured"
    else
      on_success
        (OAuth.get_authorization_url
           ~client_id
           ~redirect_uri
           ~state
           ~scopes
           ())

  let exchange_for_long_lived_token ~client_secret ~short_lived_token on_success on_error =
    OAuth_http.exchange_for_long_lived_token ~client_secret ~short_lived_token
      ~on_response:update_rate_limits
      (function
        | Ok credentials ->
            on_success credentials
        | Error err -> on_error (Error_types.error_to_string err))

  (** Exchange OAuth code for a long-lived access token (~60 days).

      Internally performs two steps: exchanges the code for a short-lived token,
      then exchanges that for a long-lived token via [exchange_for_long_lived_token].
      Callers do not need to perform a separate long-lived token exchange. *)
  let exchange_code ~code ~redirect_uri on_success on_error =
    let client_id = Config.get_env "INSTAGRAM_APP_ID" |> Option.value ~default:"" in
    let client_secret = Config.get_env "INSTAGRAM_APP_SECRET" |> Option.value ~default:"" in

    if client_id = "" || client_secret = "" then
      on_error "Instagram OAuth credentials not configured"
    else
      OAuth_http.exchange_code ~client_id ~client_secret ~redirect_uri ~code
        ~on_response:update_rate_limits
        (function
          | Ok (short_lived_creds, _user_id) ->
              (* Immediately exchange for long-lived token (60 days) *)
              exchange_for_long_lived_token ~client_secret ~short_lived_token:short_lived_creds.access_token
                on_success on_error
          | Error err ->
              on_error (Error_types.error_to_string err))

  (** Validate content length and hashtags *)
  let validate_content ~text =
    let len = String.length text in
    if len > 2200 then
      Error (Printf.sprintf "Instagram captions must be 2,200 characters or less (current: %d)" len)
    else
      let hashtag_count =
        let rec count_hashtags str pos acc =
          try
            let idx = String.index_from str pos '#' in
            count_hashtags str (idx + 1) (acc + 1)
          with Not_found -> acc
        in
        count_hashtags text 0 0
      in
      if hashtag_count > 30 then
        Error (Printf.sprintf "Instagram allows maximum 30 hashtags (current: %d)" hashtag_count)
      else
        Ok ()

  (** Validate carousel post *)
  let validate_carousel ~media_urls =
    let count = List.length media_urls in
    if count < 2 then
      Error "Instagram carousel posts require at least 2 media items"
    else if count > 10 then
      Error (Printf.sprintf "Instagram carousel posts allow maximum 10 items (current: %d)" count)
    else
      Ok ()

  (** Validate video URL *)
  let validate_video ~video_url ~media_type =
    match classify_media_url video_url with
    | `Image ->
        Error "Expected a video URL, got an image"
    | `Unsupported ext ->
        Error (Printf.sprintf "Unsupported media format '%s'" ext)
    | `Video | `Unknown ->
        (match media_type with
         | "REELS" | "VIDEO" -> Ok ()
         | _ -> Error "Invalid video media type")

  (** Validate media URLs for carousel *)
  let validate_carousel_items ~media_urls =
    let all_valid = List.for_all (fun url ->
      String.length url > 0 &&
      (String.starts_with ~prefix:"http://" url || String.starts_with ~prefix:"https://" url)
    ) media_urls in

    if not all_valid then
      Error "All carousel media items must be publicly accessible HTTP(S) URLs"
    else
      Ok ()
end

(** The Instagram Login client (graph.instagram.com), as before
    {!Make_coordinated_for} existed. *)
module Make_coordinated (Config : COORDINATED_CONFIG) =
  Make_coordinated_for (struct let api = Api.Instagram_login end) (Config)

module Make_nonblocking (Config : NONBLOCKING_CONFIG) = Make_coordinated (struct
  include Config

  let with_refresh_lock ~account_id:_ run on_success on_error =
    run on_success on_error
end)

(** {!Make_nonblocking} over a {!CONFIG} whose [sleep] blocks. Kept so
    existing implementers keep compiling; prefer {!Make_nonblocking}. *)
module Make (Config : CONFIG) = struct
  module Nonblocking_config = struct
    include Config

    let sleep ~seconds on_continue _on_error = Config.sleep seconds on_continue
  end

  include Make_nonblocking (Nonblocking_config)
end

(** Coordinated credential operations without legacy account-health writes.
    All typed results, credential persistence, and locking are preserved. *)
module Make_credentials_only (Config : COORDINATED_CONFIG) =
  Make_coordinated (struct
    include Config
    let update_health_status = Health_status.ignore_updates
  end)

(** {!Make_credentials_only} for either API: [Make_credentials_only_for
    (struct let api = Api.Unified_login end) (Config)] talks to
    graph.facebook.com with a Unified Login token. *)
module Make_credentials_only_for (Choice : API_CHOICE) (Config : COORDINATED_CONFIG) =
  Make_coordinated_for (Choice) (struct
    include Config
    let update_health_status = Health_status.ignore_updates
  end)
