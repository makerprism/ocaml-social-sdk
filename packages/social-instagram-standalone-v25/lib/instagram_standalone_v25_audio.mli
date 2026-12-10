(** Instagram Audio API: search audio for Reels and attach it at container
    creation.

    Available on the Instagram API with Unified Login and with Facebook
    Login, not with Instagram Login
    ({{:https://developers.facebook.com/documentation/instagram-platform/content-publishing/audio-api}Audio
    API}). *)

(** [audio_type] of [GET /ig_audio]. *)
type audio_type =
  | Music  (** Music authorized for third-party use (Sound Collection). *)
  | Original_sound  (** Original sounds from other Reels. *)

val string_of_audio_type : audio_type -> string

(** Inverse of {!string_of_audio_type}; [None] for anything else. *)
val audio_type_of_string : string -> audio_type option

(** One search result, with the fields as Meta returns them. *)
type track = {
  audio_id : string;
  title : string;
  artist : string option;
      (** [display_artist] for music, [ig_username] for original sounds. *)
  duration_ms : int option;  (** [duration_in_ms]. *)
  download_url : string option;
      (** Temporary preview file; expires after about 1.5 days. *)
  cover_url : string option;
      (** [cover_artwork_thumbnail_uri] (or [_url]); for original sounds
          the creator's [profile_picture_url]. *)
  preview_link : string option;  (** [on_platform_audio_preview_link]. *)
  audio_type : audio_type;
}

(** Parse a [GET /ig_audio] answer ([{"audio": [...]}]). Items without an
    [audio_id] or [title] are dropped; [audio_type] is the one asked for
    when an item does not name its own. *)
val parse_search_response :
  requested:audio_type -> string -> (track list, string) result

(** Query parameters of a search, without the token. An empty or blank
    [query] is omitted: Meta then returns trending audio. *)
val search_params :
  ig_user_id:string -> audio_type:audio_type -> query:string option ->
  (string * string list) list

(** The [audio_configuration] of a Reel container. *)
type configuration = private {
  audio_id : string;
  audio_volume : int option;  (** 1-100; Meta's default is 100. *)
  video_volume : int option;
      (** 0-100; Meta's default is 100. 0 mutes the video's own sound,
          which Meta needs when the video has no sound track. *)
}

(** Validate a configuration. [audio_id] must be a non-empty string of
    digits (an FBID); [audio_volume] 1-100; [video_volume] 0-100. *)
val configuration :
  audio_id:string -> ?audio_volume:int -> ?video_volume:int -> unit ->
  (configuration, string) result

(** The same configuration with the video's own sound muted. *)
val mute_video : configuration -> configuration

(** Whether muting the video would change the configuration. *)
val video_audible : configuration -> bool

(** The JSON object sent as the [audio_configuration] form field. *)
val configuration_json : configuration -> string

(** Instagram's rejection of attached audio on a video without a sound
    track (error 2207082). Matches a Graph error body or a container
    [status] text. *)
val is_silent_video_rejection : string -> bool
