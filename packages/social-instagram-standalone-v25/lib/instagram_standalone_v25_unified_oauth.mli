(** Connect flow of the Instagram API with Unified Login.

    Unified Login is a Facebook Login for Business configuration: the
    login URL carries a [config_id] instead of scopes, the code is
    exchanged with the {b Meta} app id and secret, and the answer is a
    Business Integration System User access token for the client's
    business portfolio. [/me] is that system user; the Instagram accounts
    the client shared come from [/me/assigned_instagram_accounts]
    ({{:https://developers.facebook.com/documentation/instagram-platform/instagram-api-with-unified-login/get-started}get
    started}). *)

(** Facebook Login for Business dialog, ["https://www.facebook.com/<v>/dialog/oauth"]. *)
val dialog_url : string

(** The login URL. [response_type=code] with
    [override_default_response_type=true], which system user token
    configurations require
    ({{:https://developers.facebook.com/documentation/facebook-login/facebook-login-for-business}Facebook
    Login for Business}). [force_login] adds [prompt=login], so a browser
    signed in to Facebook still offers the Instagram login. [rerequest] adds
    [auth_type=rerequest] to re-prompt for previously omitted permissions. *)
val authorize_url :
  client_id:string -> config_id:string -> redirect_uri:string -> state:string ->
  ?force_login:bool -> ?rerequest:bool -> unit -> string

(** An Instagram professional account the client shared. *)
type assigned_account = {
  id : string;  (** The IG user id used in request paths. *)
  username : string option;
}

(** The account's profile on [graph.facebook.com/<ig-user-id>]. *)
type profile = {
  user_id : string;
  username : string;
  name : string option;
  profile_picture_url : string option;
  biography : string option;
}

(** [{"access_token": ..., "expires_in"?: ...}]. A missing [expires_in]
    means the token does not expire (the configuration's default). *)
val parse_token_response : string -> (Social_core.credentials, string) result

val parse_assigned_accounts : string -> (assigned_account list, string) result
val parse_client_business_id : string -> (string option, string) result
val parse_profile : string -> (profile, string) result

module Make (_ : Social_core.HTTP_CLIENT) : sig
  (** [GET graph.facebook.com/<v>/oauth/access_token]. *)
  val exchange_code :
    client_id:string -> client_secret:string -> redirect_uri:string -> code:string ->
    ((Social_core.credentials, Error_types.error) result -> unit) -> unit

  (** [GET /me/assigned_instagram_accounts?fields=id,username], following
      [paging.next] (graph.facebook.com, same edge only; at most 20 pages)
      so every shared account is returned. *)
  val get_assigned_accounts :
    access_token:string -> app_secret:string ->
    ((assigned_account list, Error_types.error) result -> unit) -> unit

  (** [GET /me?fields=client_business_id]. [None] when Meta names none. *)
  val get_client_business_id :
    access_token:string -> app_secret:string ->
    ((string option, Error_types.error) result -> unit) -> unit

  (** [GET /<ig-user-id>?fields=id,username,name,profile_picture_url,biography]. *)
  val get_profile :
    access_token:string -> app_secret:string -> ig_user_id:string ->
    ((profile, Error_types.error) result -> unit) -> unit
end
