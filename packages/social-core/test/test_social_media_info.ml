module Info = Social_media_info

let ok = function
  | Ok value -> value
  | Error error -> failwith (Error_types.validation_error_to_string error)

let is_unsupported = function
  | Error (Error_types.Media_unsupported_format _) -> true
  | Ok _ | Error _ -> false
let is_error = function Ok _ -> false | Error _ -> true

let test_make () =
  let info = Info.of_kind Platform_types.Video in
  assert (Info.kind info = Platform_types.Video);
  assert (Info.kind Info.image = Platform_types.Image);
  assert (Info.kind Info.video = Platform_types.Video);
  assert (Info.kind Info.gif = Platform_types.Gif);
  assert (Info.mime_type info = None && Info.filename info = None);
  let info =
    ok (Info.make ~kind:Platform_types.Video ~mime_type:" Video/MP4; codecs=avc1 "
          ~filename:" clip.mp4 " ())
  in
  assert (Info.mime_type info = Some "video/mp4");
  assert (Info.filename info = Some "clip.mp4");
  let blank = ok (Info.make ~kind:Platform_types.Image ~mime_type:"  " ~filename:"" ()) in
  assert (Info.mime_type blank = None && Info.filename blank = None);
  (* A GIF file declared as a still image is not a contradiction. *)
  assert (not (is_error (Info.make ~kind:Platform_types.Image ~mime_type:"image/gif" ())));
  (* Contradictions and malformed values are refused as validation errors. *)
  List.iter
    (fun result -> assert (is_unsupported result))
    [ Info.make ~kind:Platform_types.Image ~mime_type:"video/mp4" ();
      Info.make ~kind:Platform_types.Video ~mime_type:"image/png" ();
      Info.make ~kind:Platform_types.Gif ~mime_type:"image/png" ();
      Info.make ~kind:Platform_types.Video ~mime_type:"mp4" ();
      Info.make ~kind:Platform_types.Video ~mime_type:"application/octet-stream" ();
      Info.make ~kind:Platform_types.Video ~filename:"a/b.mp4" ();
      Info.make ~kind:Platform_types.Video ~filename:"a\\b.mp4" ();
      Info.make ~kind:Platform_types.Video ~filename:"a\nb.mp4" ();
      Info.make ~kind:Platform_types.Video ~filename:"." ();
      Info.make ~kind:Platform_types.Video ~filename:".." ();
      Info.make ~kind:Platform_types.Video ~filename:(String.make 256 'a') () ];
  assert (not (is_error (Info.make ~kind:Platform_types.Video ~filename:(String.make 255 'a') ())))

let test_align () =
  let urls = [ "https://a/1"; "https://a/2" ] in
  let video = Some (Info.of_kind Platform_types.Video) in
  assert (Info.align ~media_urls:urls [] = Ok [ None; None ]);
  assert (Info.align ~media_urls:urls [ video; None ] = Ok [ video; None ]);
  assert (Info.align ~media_urls:[] [] = Ok []);
  (match Info.align ~media_urls:urls [ video ] with
   | Error (Error_types.Option_conflict _) -> ()
   | Ok _ | Error _ -> assert false);
  (match Info.align ~media_urls:urls [ video; video; video ] with
   | Error (Error_types.Option_conflict _) -> ()
   | Ok _ | Error _ -> assert false);
  (match Info.align ~media_urls:[] [ video ] with
   | Error (Error_types.Option_conflict _) -> ()
   | Ok _ | Error _ -> assert false);
  let per_post = [ urls; []; [ "https://a/3" ] ] in
  assert (Info.align_per_post ~media_urls_per_post:per_post []
          = Ok [ [ None; None ]; []; [ None ] ]);
  assert (Info.align_per_post ~media_urls_per_post:per_post [ []; []; [ video ] ]
          = Ok [ [ None; None ]; []; [ video ] ]);
  assert (is_error (Info.align_per_post ~media_urls_per_post:per_post [ []; [] ]));
  assert (is_error (Info.align_per_post ~media_urls_per_post:per_post [ []; [ video ]; [] ]));
  assert (is_error (Info.align_per_post ~media_urls_per_post:per_post [ [ video ]; []; [] ]))

let test_guess () =
  assert (Info.extension_of_url "https://cdn.example.com/a/Clip.MP4?sig=x.jpg" = Some ".mp4");
  assert (Info.extension_of_url "https://media.example.com/serve/a2V5/1712345678/c2ln" = None);
  (* A query string that looks like an extension does not count. *)
  assert (Info.guess_kind "https://media.example.com/serve/key?sig=abc.mp4" = None);
  assert (Info.guess_kind "https://media.example.com/serve/key#frag.mp4" = None);
  (* Dots in the host or in directories do not count either. *)
  assert (Info.guess_kind "https://cdn.mp4.example.com/serve/key" = None);
  assert (Info.guess_kind "https://cdn.example.com/v1.mp4/key" = None);
  assert (Info.guess_kind "https://cdn.example.com/a/photo.JPEG" = Some Platform_types.Image);
  assert (Info.guess_kind "https://cdn.example.com/a/funny.gif" = Some Platform_types.Gif);
  assert (Info.guess_kind "https://cdn.example.com/a/clip.webm" = Some Platform_types.Video);
  assert (Info.guess_kind ~extensions:[ ".mp4" ] "https://cdn.example.com/a/clip.webm" = None);
  assert (Info.guess_kind ~extensions:[ ".mp4" ] "https://cdn.example.com/a/clip.mp4"
          = Some Platform_types.Video);
  (* The allow-list is spelled like kind_of_extension accepts it. *)
  assert (Info.guess_kind ~extensions:[ "mp4" ] "https://cdn.example.com/a/clip.mp4"
          = Some Platform_types.Video);
  assert (Info.guess_kind ~extensions:[ ".MP4" ] "https://cdn.example.com/a/clip.MP4"
          = Some Platform_types.Video);
  assert (Info.guess_kind ~extensions:[ "MOV" ] "https://cdn.example.com/a/clip.mp4" = None);
  assert (Info.guess_kind "https://cdn.example.com/a/notes.txt" = None);
  List.iter
    (fun ext -> assert (Info.kind_of_extension ext = Some Platform_types.Image))
    [ ".jpg"; "jpeg"; ".PNG"; ".webp" ];
  List.iter
    (fun ext -> assert (Info.kind_of_extension ext = Some Platform_types.Video))
    [ ".mp4"; ".mov"; ".m4v"; ".webm"; ".mpeg"; ".mkv"; ".avi" ];
  assert (Info.kind_of_extension ".gif" = Some Platform_types.Gif);
  assert (Info.kind_of_extension ".heic" = Some Platform_types.Image);
  assert (Info.kind_of_extension ".tiff" = None);
  assert (Info.kind_of_mime_type "video/mp4; codecs=avc1" = Some Platform_types.Video);
  assert (Info.kind_of_mime_type "IMAGE/GIF" = Some Platform_types.Gif);
  assert (Info.kind_of_mime_type "image/png" = Some Platform_types.Image);
  assert (Info.kind_of_mime_type "application/octet-stream" = None)

let test_upload () =
  let video = Info.video in
  let up ~detected info = Info.upload_mime_type ~detected info in
  assert (up ~detected:(Some "video/quicktime") video = Ok "video/quicktime");
  (* A download that says nothing: the declaration stands in. *)
  assert (up ~detected:(Some "application/octet-stream") video = Ok "video/mp4");
  assert (up ~detected:(Some "binary/octet-stream") video = Ok "video/mp4");
  assert (up ~detected:None Info.image = Ok "image/jpeg");
  (* Bytes of the other family contradict the declaration. *)
  assert (is_unsupported (up ~detected:(Some "image/png") video));
  assert (is_unsupported (up ~detected:(Some "image/png") Info.gif));
  assert (is_unsupported (up ~detected:(Some "video/mp4") Info.image));
  (* A non-media download (an error page) is never uploaded. *)
  assert (is_unsupported (up ~detected:(Some "text/html; charset=utf-8") video));
  assert (is_unsupported (up ~detected:(Some "application/json") Info.image));
  assert (up ~detected:(Some "image/gif") Info.image = Ok "image/gif");
  let declared = ok (Info.make ~kind:Platform_types.Video ~mime_type:"video/webm" ~filename:"c.webm" ()) in
  assert (up ~detected:(Some "video/mp4") declared = Ok "video/webm");
  assert (up ~detected:(Some "application/octet-stream") declared = Ok "video/webm");
  assert (is_unsupported (up ~detected:(Some "text/plain") declared));
  assert (Info.upload_filename ~stem:"video" ~mime_type:"video/mp4" declared = "c.webm");
  assert (Info.upload_filename ~stem:"video" ~mime_type:"video/quicktime" video = "video.mov");
  assert (Info.upload_filename ~stem:"poster" ~mime_type:"image/jpeg" Info.image = "poster.jpg");
  assert (Info.upload_filename ~stem:"image" ~mime_type:"image/heic" Info.image = "image.heic");
  (* Unknown to the table: no extension rather than a wrong one. *)
  assert (Info.upload_filename ~stem:"video" ~mime_type:"video/x-unknown" video = "video");
  assert (Info.upload_filename ~stem:"image" ~mime_type:"image/x-raw" Info.image = "image")

let () =
  test_make ();
  test_align ();
  test_guess ();
  test_upload ();
  print_endline "social_media_info: all tests passed"
