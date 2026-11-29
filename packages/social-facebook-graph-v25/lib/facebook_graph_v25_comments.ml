type filter =
  | Toplevel
  | Stream

type order =
  | Chronological
  | Reverse_chronological

let string_of_filter = function
  | Toplevel -> "toplevel"
  | Stream -> "stream"

let string_of_order = function
  | Chronological -> "chronological"
  | Reverse_chronological -> "reverse_chronological"

type author = {
  author_id : string;
  author_name : string option;
}

type comment = {
  media : Social_reply_media.t list; (** Empty when no displayable attachment is returned. *)
  id : string;
  message : string option;
  created_time : string option;
  from : author option;
  permalink_url : string option;
  parent_id : string option;
}

let fields = "id,message,created_time,from{id,name},permalink_url,parent{id},attachment{type,media{image{src,width,height}},url}"

module J = Social_json_reader

let parse_author json =
  Option.map
    (fun author_id -> { author_id; author_name = J.nonempty_string_opt (J.member "name" json) })
    (J.nonempty_string_opt (J.member "id" json))

let parse_media json =
  let attachment = J.member "attachment" json in
  let image = J.path ["media"; "image"] attachment in
  let kind = match J.string_opt (J.member "type" attachment) with
    | Some "photo" -> Social_reply_media.Image
    | Some "video_inline" -> Video
    | Some "sticker" | Some "animated_image_share" -> Animated
    | _ -> Other
  in
  let src = J.nonempty_string_opt (J.member "src" image) in
  Option.to_list (Social_reply_media.make ~kind ~display_url:src
    ?full_size_url:(if kind = Social_reply_media.Image then src else None)
    ?width:(J.int_opt (J.member "width" image))
    ?height:(J.int_opt (J.member "height" image)) ())

let parse_comment json =
  match J.nonempty_string_opt (J.member "id" json) with
  | None -> failwith "comment without an id"
  | Some id ->
      {
        media = parse_media json;
        id;
        message = J.nonempty_string_opt (J.member "message" json);
        created_time = J.nonempty_string_opt (J.member "created_time" json);
        from = parse_author (J.member "from" json);
        permalink_url = J.nonempty_string_opt (J.member "permalink_url" json);
        parent_id = J.nonempty_string_opt (J.member "id" (J.member "parent" json));
      }
