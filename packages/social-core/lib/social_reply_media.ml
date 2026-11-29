(** Displayable media attached to a read-side post or comment. *)
type kind = Image | Video | Animated | Other

type t = {
  kind : kind;
  display_url : string;
  full_size_url : string option;
  alt_text : string option;
  width : int option;
  height : int option;
}

(** Missing previews are omitted rather than using a video as an image.
    Dimensions retain provider semantics (Bluesky supplies aspect ratios). *)
let make ~kind ~display_url ?full_size_url ?alt_text ?width ?height () =
  match display_url with
  | None | Some "" -> None
  | Some display_url ->
      Some { kind; display_url; full_size_url; alt_text; width; height }
