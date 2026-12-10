type t =
  | Instagram_login
  | Unified_login

let api_version = "v25.0"

let graph_api_host = function
  | Instagram_login -> "https://graph.instagram.com"
  | Unified_login -> "https://graph.facebook.com"

let graph_api_base api = graph_api_host api ^ "/" ^ api_version

let paging_url_hosts = function
  | Instagram_login -> [ "graph.instagram.com" ]
  | Unified_login -> [ "graph.facebook.com" ]

let app_secret_env = function
  | Instagram_login -> "INSTAGRAM_APP_SECRET"
  | Unified_login -> "FACEBOOK_APP_SECRET"

type permission =
  | Basic
  | Content_publish
  | Manage_comments
  | Manage_insights
  | Manage_messages

let permission_name api permission =
  match api, permission with
  | Instagram_login, Basic -> "instagram_business_basic"
  | Instagram_login, Content_publish -> "instagram_business_content_publish"
  | Instagram_login, Manage_comments -> "instagram_business_manage_comments"
  | Instagram_login, Manage_insights -> "instagram_business_manage_insights"
  | Instagram_login, Manage_messages -> "instagram_business_manage_messages"
  | Unified_login, Basic -> "instagram_basic"
  | Unified_login, Content_publish -> "instagram_content_publish"
  | Unified_login, Manage_comments -> "instagram_manage_comments"
  | Unified_login, Manage_insights -> "instagram_manage_insights"
  | Unified_login, Manage_messages -> "instagram_manage_messages"

let to_string = function
  | Instagram_login -> "instagram_login"
  | Unified_login -> "unified_login"

let of_string = function
  | "instagram_login" -> Some Instagram_login
  | "unified_login" -> Some Unified_login
  | _ -> None
