module M = Social_reply_media
let json = Yojson.Basic.from_string
let only = function [item] -> item | _ -> failwith "expected one media item"

(* Graph API Comment.attachment schema:
   https://developers.facebook.com/docs/graph-api/reference/comment/
   Synthetic URLs and IDs, documented type/media/image/url shape. *)
module C = Social_facebook_graph_v25.Comments
let parse body = C.parse_comment (json body)
let () =
  assert ((parse {|{"id":"123_456","message":"Hello","attachment":null}|}).media = []);
  assert ((parse {|{"id":"123_457"}|}).media = []);
  List.iter (fun (typ,kind) ->
    let body = Printf.sprintf {|{"id":"123_458","attachment":{"type":"%s","media":{"image":{"src":"https://cdn.example/photo.jpg","width":640,"height":480}},"url":"https://facebook.example/object"}}|} typ in
    let c = parse body in
    let m = only c.media in
    assert (c.message = None && m.kind = kind);
    assert (m.display_url = "https://cdn.example/photo.jpg");
    assert (m.width = Some 640 && m.height = Some 480 && m.alt_text = None);
    assert (m.full_size_url = if kind = M.Image then Some m.display_url else None))
    ["photo",M.Image; "video_inline",M.Video; "sticker",M.Animated;
     "animated_image_share",M.Animated; "share",M.Other; "future",M.Other];
  assert ((parse {|{"id":"1","attachment":{"type":"share","url":"https://example.com/"}}|}).media = []);
  assert ((parse {|{"id":"1","attachment":{"media":{"image":{"src":""}}}}|}).media = []);
  assert (let re = Str.regexp_string "attachment{type,media{image{src,width,height}},url}" in
    try ignore (Str.search_forward re C.fields 0); true with Not_found -> false)
