(** Caller-declared media kind, MIME type and filename. See the
    interface. *)

type kind = Platform_types.media_type

type t = {
  kind : kind;
  mime_type : string option;
  filename : string option;
}

(* The one extension table: extension, kind, and the MIME type an upload
   of that extension carries. The first row for a MIME type is the
   extension {!upload_filename} picks for it. *)
let extension_table : (string * kind * string) list =
  [
    (".jpg", Platform_types.Image, "image/jpeg");
    (".jpeg", Platform_types.Image, "image/jpeg");
    (".png", Platform_types.Image, "image/png");
    (".webp", Platform_types.Image, "image/webp");
    (".heic", Platform_types.Image, "image/heic");
    (".heif", Platform_types.Image, "image/heif");
    (".avif", Platform_types.Image, "image/avif");
    (".gif", Platform_types.Gif, "image/gif");
    (".mp4", Platform_types.Video, "video/mp4");
    (".mov", Platform_types.Video, "video/quicktime");
    (".m4v", Platform_types.Video, "video/x-m4v");
    (".webm", Platform_types.Video, "video/webm");
    (".mpeg", Platform_types.Video, "video/mpeg");
    (".mkv", Platform_types.Video, "video/x-matroska");
    (".avi", Platform_types.Video, "video/x-msvideo");
  ]

let default_mime_type = function
  | Platform_types.Image -> "image/jpeg"
  | Platform_types.Gif -> "image/gif"
  | Platform_types.Video -> "video/mp4"

(* Longest filename most file systems and upload APIs accept. *)
let max_filename_bytes = 255

let blank_to_none = function
  | None -> None
  | Some value ->
      let trimmed = String.trim value in
      if trimmed = "" then None else Some trimmed

let normalize_mime_type raw =
  let without_params =
    match String.index_opt raw ';' with
    | Some i -> String.sub raw 0 i
    | None -> raw
  in
  String.lowercase_ascii (String.trim without_params)

let is_well_formed_mime_type mime =
  match String.split_on_char '/' mime with
  | [ top; sub ] -> top <> "" && sub <> ""
  | _ -> false

let kind_of_mime_type raw =
  let mime = normalize_mime_type raw in
  if mime = "image/gif" then Some Platform_types.Gif
  else if String.starts_with ~prefix:"image/" mime then Some Platform_types.Image
  else if String.starts_with ~prefix:"video/" mime then Some Platform_types.Video
  else None

(* Whether a normalized MIME type may carry an item of [kind]. An [Image]
   accepts any image type, GIF included: a still-image declaration of a
   GIF file is not a contradiction. *)
let mime_type_fits_kind kind mime =
  match kind, kind_of_mime_type mime with
  | Platform_types.Image, Some (Platform_types.Image | Platform_types.Gif) -> true
  | Platform_types.Gif, Some Platform_types.Gif -> true
  | Platform_types.Video, Some Platform_types.Video -> true
  | (Platform_types.Image | Platform_types.Gif | Platform_types.Video),
    (Some (Platform_types.Image | Platform_types.Gif | Platform_types.Video) | None) ->
      false

let is_safe_filename name =
  name <> "." && name <> ".."
  && String.length name <= max_filename_bytes
  && String.for_all
       (fun c -> c <> '/' && c <> '\\' && Char.code c >= 32 && Char.code c <> 127)
       name

let kind_name = function
  | Platform_types.Image -> "Image"
  | Platform_types.Gif -> "Gif"
  | Platform_types.Video -> "Video"

let of_kind kind = { kind; mime_type = None; filename = None }
let image = of_kind Platform_types.Image
let video = of_kind Platform_types.Video
let gif = of_kind Platform_types.Gif

let unsupported fmt = Printf.ksprintf (fun msg -> Error_types.Media_unsupported_format msg) fmt

let validate_mime_type kind = function
  | None -> Ok None
  | Some raw ->
      let mime = normalize_mime_type raw in
      if not (is_well_formed_mime_type mime) then
        Error (unsupported "media_info: %S is not a MIME type (type/subtype)" raw)
      else if not (mime_type_fits_kind kind mime) then
        Error (unsupported "media_info: MIME type %S contradicts kind %s" mime (kind_name kind))
      else Ok (Some mime)

let validate_filename = function
  | None -> Ok None
  | Some name ->
      if is_safe_filename name then Ok (Some name)
      else
        Error
          (unsupported
             "media_info: filename %S must be a bare name of at most %d bytes, not \
              \".\" or \"..\", without path separators or control characters"
             name max_filename_bytes)

let make ~kind ?mime_type ?filename () =
  match validate_mime_type kind (blank_to_none mime_type) with
  | Error _ as error -> error
  | Ok mime_type ->
      (match validate_filename (blank_to_none filename) with
       | Error _ as error -> error
       | Ok filename -> Ok { kind; mime_type; filename })

let kind info = info.kind
let mime_type info = info.mime_type
let filename info = info.filename

let align ~media_urls infos =
  let url_count = List.length media_urls in
  match infos with
  | [] -> Ok (List.map (fun _ -> None) media_urls)
  | _ :: _ ->
      let info_count = List.length infos in
      if info_count = url_count then Ok infos
      else
        Error
          (Error_types.Option_conflict
             (Printf.sprintf
                "media_info has %d entries for %d media URLs: give exactly one \
                 entry per URL (None to infer that item from its URL) or omit \
                 media_info"
                info_count url_count))

let align_post ~index ~media_urls infos =
  match align ~media_urls infos with
  | Ok aligned -> Ok aligned
  | Error _ ->
      Error
        (Error_types.Option_conflict
           (Printf.sprintf
              "media_info_per_post: post %d has %d media_info entries for %d \
               media URLs: give exactly one entry per URL (None to infer that \
               item from its URL) or an empty list"
              index (List.length infos) (List.length media_urls)))

let align_per_post ~media_urls_per_post infos_per_post =
  match infos_per_post with
  | [] -> Ok (List.map (List.map (fun _ -> None)) media_urls_per_post)
  | _ :: _ ->
      let post_count = List.length media_urls_per_post in
      let info_post_count = List.length infos_per_post in
      if info_post_count <> post_count then
        Error
          (Error_types.Option_conflict
             (Printf.sprintf
                "media_info_per_post has %d posts for %d posts in \
                 media_urls_per_post: give one list per post or omit \
                 media_info_per_post"
                info_post_count post_count))
      else
        let aligned =
          List.mapi
            (fun index (media_urls, infos) -> align_post ~index ~media_urls infos)
            (List.combine media_urls_per_post infos_per_post)
        in
        List.fold_right
          (fun post acc ->
            match post, acc with
            | Error error, _ -> Error error
            | Ok _, Error error -> Error error
            | Ok post, Ok posts -> Ok (post :: posts))
          aligned (Ok [])

let normalize_extension ext =
  let lowered = String.lowercase_ascii (String.trim ext) in
  if String.starts_with ~prefix:"." lowered then lowered else "." ^ lowered

let kind_of_extension ext =
  let ext = normalize_extension ext in
  List.find_map
    (fun (candidate, kind, _mime) -> if candidate = ext then Some kind else None)
    extension_table

let extension_of_url url =
  match Content_validator.url_file_extension url with
  | "" | "." -> None
  | ext -> Some ext

let guess_kind ?extensions url =
  match extension_of_url url with
  | None -> None
  | Some ext ->
      let allowed =
        match extensions with
        | None -> true
        | Some allowed -> List.exists (fun entry -> normalize_extension entry = ext) allowed
      in
      if allowed then kind_of_extension ext else None

(* A detected type that says nothing about the bytes: the declaration may
   stand in for it. *)
let is_uninformative_mime_type mime =
  mime = "application/octet-stream" || String.starts_with ~prefix:"binary/" mime

let upload_mime_type ~detected info =
  let chosen detected_fits =
    match info.mime_type, detected_fits with
    | Some declared, _ -> declared
    | None, Some detected -> detected
    | None, None -> default_mime_type info.kind
  in
  match Option.map normalize_mime_type detected with
  | None -> Ok (chosen None)
  | Some mime when (not (is_well_formed_mime_type mime)) || is_uninformative_mime_type mime ->
      Ok (chosen None)
  | Some mime when mime_type_fits_kind info.kind mime -> Ok (chosen (Some mime))
  | Some mime ->
      (match kind_of_mime_type mime with
       | Some _ ->
           Error
             (unsupported "media_info declares %s but the download is %s"
                (kind_name info.kind) mime)
       | None ->
           Error
             (unsupported "the download is %s, not media (media_info declares %s)" mime
                (kind_name info.kind)))

let upload_filename ~stem ~mime_type info =
  match info.filename with
  | Some name -> name
  | None ->
      let mime = normalize_mime_type mime_type in
      let extension =
        List.find_map
          (fun (ext, _kind, candidate) -> if candidate = mime then Some ext else None)
          extension_table
      in
      stem ^ Option.value extension ~default:""
