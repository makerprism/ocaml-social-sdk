let () =
  let open Social_reply_media in
  assert (make ~kind:Image ~display_url:None () = None);
  assert (make ~kind:Video ~display_url:(Some "") () = None);
  match make ~kind:Animated ~display_url:(Some "https://cdn.example/preview.png")
    ~full_size_url:"https://cdn.example/original.gif" ~alt_text:""
    ~width:640 ~height:480 () with
  | Some m ->
      assert (m.kind = Animated && m.display_url = "https://cdn.example/preview.png");
      assert (m.full_size_url = Some "https://cdn.example/original.gif");
      assert (m.alt_text = Some "" && m.width = Some 640 && m.height = Some 480)
  | None -> assert false
