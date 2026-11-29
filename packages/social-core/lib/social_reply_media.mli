(** Normalized media returned by read-side post/comment APIs. *)
type kind = Image | Video | Animated | Other

type t = {
  kind : kind;
  display_url : string;
  (** Image source or video/animation preview. [Other] URLs have
      provider-defined semantics (for example an audio preview). *)
  full_size_url : string option;
  (** Original media URL when supplied; may be a video file for [Video]. *)
  alt_text : string option;
  width : int option;
  height : int option;
  (** Provider dimensions; Bluesky supplies aspect-ratio components,
      which are not necessarily pixel dimensions. *)
}

val make :
  kind:kind -> display_url:string option -> ?full_size_url:string ->
  ?alt_text:string -> ?width:int -> ?height:int -> unit -> t option
(** Returns [None] if the display URL is absent or empty. *)
