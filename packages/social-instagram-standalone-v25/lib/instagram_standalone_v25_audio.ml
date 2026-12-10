type audio_type =
  | Music
  | Original_sound

let string_of_audio_type = function
  | Music -> "music"
  | Original_sound -> "original_sound"

let audio_type_of_string = function
  | "music" -> Some Music
  | "original_sound" -> Some Original_sound
  | _ -> None

type track = {
  audio_id : string;
  title : string;
  artist : string option;
  duration_ms : int option;
  download_url : string option;
  cover_url : string option;
  preview_link : string option;
  audio_type : audio_type;
}

let non_empty_string = function
  | `String s when String.trim s <> "" -> Some s
  | `String _ | `Null | `Bool _ | `Int _ | `Float _ | `List _ | `Assoc _ -> None

(* Meta documents [audio_id] as a string but FBIDs leak through as numbers
   on some Graph edges; accept both. *)
let id_string = function
  | `Int i -> Some (string_of_int i)
  | other -> non_empty_string other

let int_field = function
  | `Int i -> Some i
  | `Float f -> Some (int_of_float f)
  | `String s -> int_of_string_opt s
  | `Null | `Bool _ | `List _ | `Assoc _ -> None

let field name = function
  | `Assoc fields -> Option.value ~default:`Null (List.assoc_opt name fields)
  | `Null | `Bool _ | `Int _ | `Float _ | `String _ | `List _ -> `Null

let first_some options = List.find_map Fun.id options

let track_of_json ~requested json =
  let str name = non_empty_string (field name json) in
  match id_string (field "audio_id" json), str "title" with
  | Some audio_id, Some title ->
      let audio_type =
        match field "audio_type" json with
        | `String s -> Option.value ~default:requested (audio_type_of_string s)
        | `Null | `Bool _ | `Int _ | `Float _ | `List _ | `Assoc _ -> requested
      in
      Some
        {
          audio_id;
          title;
          artist = first_some [ str "display_artist"; str "ig_username" ];
          duration_ms = int_field (field "duration_in_ms" json);
          download_url = str "download_url";
          cover_url =
            first_some
              [ str "cover_artwork_thumbnail_uri";
                str "cover_artwork_thumbnail_url";
                str "profile_picture_url" ];
          preview_link = str "on_platform_audio_preview_link";
          audio_type;
        }
  | Some _, None | None, (Some _ | None) -> None

let parse_search_response ~requested body =
  match Yojson.Basic.from_string body with
  | exception Yojson.Json_error message -> Error ("Invalid JSON: " ^ message)
  | json -> (
      match field "audio" json with
      | `List items -> Ok (List.filter_map (track_of_json ~requested) items)
      | `Null -> Ok []
      | `Bool _ | `Int _ | `Float _ | `String _ | `Assoc _ ->
          Error "Audio search answer has no audio list")

let search_params ~ig_user_id ~audio_type ~query =
  [ ("audio_type", [ string_of_audio_type audio_type ]);
    ("user_id", [ ig_user_id ]) ]
  @
  match query with
  | Some q when String.trim q <> "" -> [ ("search_query", [ String.trim q ]) ]
  | Some _ | None -> []

type configuration = {
  audio_id : string;
  audio_volume : int option;
  video_volume : int option;
}

let is_digits s = s <> "" && String.for_all (fun c -> c >= '0' && c <= '9') s

let check_range ~name ~min ~max = function
  | None -> Ok ()
  | Some v when v >= min && v <= max -> Ok ()
  | Some v -> Error (Printf.sprintf "%s must be between %d and %d, got %d" name min max v)

let configuration ~audio_id ?audio_volume ?video_volume () =
  let audio_id = String.trim audio_id in
  if not (is_digits audio_id) then Error "audio_id must be a numeric Instagram audio id"
  else
    match
      ( check_range ~name:"audio_volume" ~min:1 ~max:100 audio_volume,
        check_range ~name:"video_volume" ~min:0 ~max:100 video_volume )
    with
    | Ok (), Ok () -> Ok { audio_id; audio_volume; video_volume }
    | Error e, _ | Ok (), Error e -> Error e

let mute_video config = { config with video_volume = Some 0 }

let video_audible config =
  match config.video_volume with Some 0 -> false | Some _ | None -> true

let configuration_json config =
  let volume name = function Some v -> [ (name, `Int v) ] | None -> [] in
  Yojson.Basic.to_string
    (`Assoc
      ([ ("audio_id", `String config.audio_id) ]
      @ volume "audio_volume" config.audio_volume
      @ volume "video_volume" config.video_volume))

let silent_video_code = "2207082"

let is_silent_video_rejection text =
  let n = String.length text and m = String.length silent_video_code in
  let rec scan i =
    i + m <= n && (String.sub text i m = silent_video_code || scan (i + 1))
  in
  scan 0
