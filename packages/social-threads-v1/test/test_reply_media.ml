module M = Social_reply_media
let json = Yojson.Basic.from_string
let only = function [item] -> item | _ -> failwith "expected one media item"

(* Based on Meta's replies/conversations example and documented media fields:
   https://developers.facebook.com/documentation/threads/retrieve-and-manage-replies/replies-and-conversations
   Child media fields: /threads/retrieve-and-discover-posts/retrieve-posts.
   URLs are synthetic; these are schema fixtures, not live API captures. *)
let parse body = Social_threads_v1.parse_thread_post (json body)
let () =
  let plain = parse {|{"id":"1234567890","text":"First Reply","media_type":"TEXT_POST","is_reply":true,"root_post":{"id":"1234567890"}}|} in
  assert (plain.media = []);
  let photo = parse {|{"id":"1","media_type":"IMAGE","media_url":"https://cdn.example/photo.jpg","alt_text":"A cat"}|} in
  let m = only photo.media in
  assert (m.kind = M.Image && m.display_url = "https://cdn.example/photo.jpg");
  assert (m.full_size_url = photo.media_url && m.alt_text = Some "A cat");
  assert (m.width = None && m.height = None);
  let album = parse {|{"id":"2","media_type":"CAROUSEL_ALBUM","media_url":"https://cdn.example/cover.jpg","children":{"data":[{"media_type":"IMAGE","media_url":"https://cdn.example/one.jpg","alt_text":"First"},{"media_type":"VIDEO","media_url":"https://cdn.example/two.mp4","thumbnail_url":"https://cdn.example/two.jpg","alt_text":"Second"}]}}|} in
  (match album.media with
   | [a;b] -> assert (a.kind = M.Image && a.alt_text = Some "First");
       assert (b.kind = M.Video && b.display_url = "https://cdn.example/two.jpg"
         && b.full_size_url = Some "https://cdn.example/two.mp4")
   | _ -> assert false);
  let fallback = parse {|{"id":"3","media_type":"CAROUSEL_ALBUM","media_url":"https://cdn.example/cover.jpg","children":{"data":[]}}|} in
  assert ((only fallback.media).display_url = "https://cdn.example/cover.jpg");
  let gif = parse {|{"id":"4","media_type":"TEXT_POST","gif_url":"https://cdn.example/animation.gif"}|} in
  assert ((only gif.media).kind = M.Animated);
  List.iter (fun body -> assert ((parse body).media = []))
    [{|{"id":"5","media_type":"VIDEO","media_url":"https://cdn.example/video.mp4"}|};
     {|{"id":"6","media_type":"REPOST_FACADE"}|};
     {|{"id":"7","media_type":"AUDIO"}|};
     {|{"id":"8","children":null,"media_url":null}|}];
  assert (List.mem "gif_url" (String.split_on_char ',' Social_threads_v1.reply_fields));
  assert (let re = Str.regexp_string "children{media_type,media_url,thumbnail_url,alt_text}" in
    try ignore (Str.search_forward re Social_threads_v1.reply_fields 0); true with Not_found -> false)
