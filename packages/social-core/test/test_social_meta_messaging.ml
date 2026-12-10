(* Social_meta_messaging: the Conversations API shapes. *)

module M = Social_meta_messaging

let parse body = M.parse_message (Yojson.Basic.from_string body)

let () =
  (* A story mention carries only the link, no text. *)
  let mention =
    parse
      {|{"id":"m1","created_time":"2026-12-10T09:00:00+0000","from":{"id":"1","username":"singer"},
         "story":{"mention":{"link":"https://cdn.example/s.mp4","id":"s1"}}}|}
  in
  (match mention.story with
   | Some (M.Story_mention { link = Some _; story_id = Some "s1" }) -> ()
   | Some (M.Story_mention _ | M.Story_reply _) | None -> assert false);
  assert (mention.text = None);
  assert (not mention.is_unsupported);
  (* Video, file and share attachments; an unreadable image is left out. *)
  let media =
    parse
      {|{"id":"m2","message":"look","is_unsupported":true,
         "attachments":{"data":[{"video_data":{"url":"https://v.example/v.mp4","preview_url":"https://v.example/p.jpg"}},
                                {"file_url":"https://f.example/menu.pdf","name":"menu.pdf"},
                                {"image_data":{"width":10}}]},
         "shares":{"data":[{"link":"https://www.instagram.com/p/abc/"},{}]}}|}
  in
  (match media.attachments with
   | [ M.Video { url = Some _; preview_url = Some _ }; M.File { name = Some "menu.pdf"; _ } ] -> ()
   | _ -> assert false);
  assert (List.length media.shares = 1);
  assert media.is_unsupported;
  (* An id is required. *)
  (match parse {|{"message":"x"}|} with
   | _ -> assert false
   | exception Failure _ -> ());
  assert (M.conversation_fields ~messages_limit:99 = M.conversation_fields ~messages_limit:20);
  assert (
    String.starts_with ~prefix:"id,updated_time,participants,messages.limit(5){"
      (M.conversation_fields ~messages_limit:5));
  assert (M.parse_send_response {|{"recipient_id":"1","message_id":"mid.1"}|} = Ok "mid.1");
  assert (Result.is_error (M.parse_send_response {|{"recipient_id":"1"}|}));
  assert (Result.is_error (M.parse_send_response "<html>"));
  (match M.send_params ~recipient_id:"7" ~text:{|say "hi"|} M.Response with
   | [ ("recipient", {|{"id":"7"}|}); ("message", {|{"text":"say \"hi\""}|});
       ("messaging_type", "RESPONSE") ] -> ()
   | _ -> assert false);
  print_endline "Social_meta_messaging ok"
