(** Which Instagram API a client talks to.

    Instagram offers the same content-publishing, insights and comment
    endpoints on two hosts, each reached with a different login:

    - {b Instagram Login} (Business Login for Instagram): Instagram User
      access tokens on [graph.instagram.com], [instagram_business_*]
      permissions, the Instagram app id and secret.
    - {b Unified Login} (Facebook Login for Business configuration with a
      [config_id]): Business Integration System User access tokens on
      [graph.facebook.com], [instagram_*] permissions, the Meta app id and
      secret. No Facebook Page is needed.

    Request bodies are the same on both
    ({{:https://developers.facebook.com/documentation/instagram-platform/instagram-api-with-instagram-login/migration-guide}migration
    guide}, "Update your API calls"). Features that ship only on
    graph.facebook.com, such as the Audio API, are refused on
    [Instagram_login]. *)

type t =
  | Instagram_login
  | Unified_login

(** Graph API version both hosts are called with, e.g. ["v25.0"]. *)
val api_version : string

(** Unversioned host, e.g. ["https://graph.instagram.com"]. *)
val graph_api_host : t -> string

(** Versioned API base, e.g. ["https://graph.facebook.com/v25.0"]. *)
val graph_api_base : t -> string

(** Hosts a [paging.next] URL may point at before a reader sends the
    caller's token to it. *)
val paging_url_hosts : t -> string list

(** Environment variable holding the app secret used for
    [appsecret_proof]: the Instagram app secret on [Instagram_login], the
    Meta app secret on [Unified_login]. *)
val app_secret_env : t -> string

(** Permission names, as Meta spells them for this API
    ({{:https://developers.facebook.com/documentation/instagram-platform/instagram-api-with-unified-login/permissions}mapping}). *)
type permission =
  | Basic
  | Content_publish
  | Manage_comments
  | Manage_insights
  | Manage_messages

val permission_name : t -> permission -> string

(** ["instagram_login"] / ["unified_login"], for storage. *)
val to_string : t -> string

(** Inverse of {!to_string}; [None] for any other spelling. *)
val of_string : string -> t option
