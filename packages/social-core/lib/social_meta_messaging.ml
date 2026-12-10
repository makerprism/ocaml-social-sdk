type inbox =
  | Instagram
  | Messenger

let string_of_inbox = function
  | Instagram -> "instagram"
  | Messenger -> "messenger"

type participant = {
  id : string;
  username : string option;
  name : string option;
}

type image = {
  url : string;
  preview_url : string option;
  width : int option;
  height : int option;
}

type attachment =
  | Image of image
  | Video of { url : string option; preview_url : string option }
  | File of { url : string option; name : string option }

type share = {
  link : string option;
  name : string option;
}

type story =
  | Story_mention of { link : string option; story_id : string option }
  | Story_reply of { link : string option; story_id : string option }

type message = {
  id : string;
  created_time : string option;
  from : participant option;
  to_ : participant list;
  text : string option;
  attachments : attachment list;
  shares : share list;
  story : story option;
  is_unsupported : bool;
}

type conversation = {
  id : string;
  updated_time : string option;
  participants : participant list;
  messages : message list;
}

let max_readable_messages = 20

let message_fields =
  "id,created_time,from,to,message,attachments{id,name,file_url,image_data,video_data},shares{link,name},story,is_unsupported"

let conversation_fields ~messages_limit =
  let limit = max 1 (min max_readable_messages messages_limit) in
  Printf.sprintf "id,updated_time,participants,messages.limit(%d){%s}" limit message_fields

let member key = function
  | `Assoc fields -> Option.value ~default:`Null (List.assoc_opt key fields)
  | `Null | `Bool _ | `Int _ | `Float _ | `String _ | `List _ -> `Null

let non_empty_string = function
  | `String s when String.trim s <> "" -> Some s
  | `String _ | `Null | `Bool _ | `Int _ | `Float _ | `List _ | `Assoc _ -> None

let positive_int = function
  | `Int n when n > 0 -> Some n
  | `Int _ | `Null | `Bool _ | `Float _ | `String _ | `List _ | `Assoc _ -> None

(* An edge expansion: [{ "data": [...] }]. Anything else reads as empty. *)
let data_items json =
  match member "data" json with
  | `List items -> items
  | `Null | `Bool _ | `Int _ | `Float _ | `String _ | `Assoc _ -> []

let parse_participant json =
  match non_empty_string (member "id" json) with
  | None -> None
  | Some id ->
      Some
        {
          id;
          username = non_empty_string (member "username" json);
          name = non_empty_string (member "name" json);
        }

let as_object = function
  | `Assoc _ as json -> Some json
  | `Null | `Bool _ | `Int _ | `Float _ | `String _ | `List _ -> None

let parse_attachment json =
  match as_object (member "image_data" json), as_object (member "video_data" json) with
  | Some image, (Some _ | None) -> (
      match non_empty_string (member "url" image) with
      | Some url ->
          Some
            (Image
               {
                 url;
                 preview_url = non_empty_string (member "preview_url" image);
                 width = positive_int (member "width" image);
                 height = positive_int (member "height" image);
               })
      | None -> None)
  | None, Some video ->
      Some
        (Video
           {
             url = non_empty_string (member "url" video);
             preview_url = non_empty_string (member "preview_url" video);
           })
  | None, None -> (
      match non_empty_string (member "file_url" json) with
      | Some url -> Some (File { url = Some url; name = non_empty_string (member "name" json) })
      | None -> None)

let parse_share json =
  match non_empty_string (member "link" json), non_empty_string (member "name" json) with
  | None, None -> None
  | link, name -> Some { link; name }

let story_ref json =
  (non_empty_string (member "link" json), non_empty_string (member "id" json))

let parse_story json =
  match as_object (member "mention" json), as_object (member "reply_to" json) with
  | Some mention, (Some _ | None) ->
      let link, story_id = story_ref mention in
      Some (Story_mention { link; story_id })
  | None, Some reply_to ->
      let link, story_id = story_ref reply_to in
      Some (Story_reply { link; story_id })
  | None, None -> None

let parse_message json =
  match non_empty_string (member "id" json) with
  | None -> failwith "message without an id"
  | Some id ->
      {
        id;
        created_time = non_empty_string (member "created_time" json);
        from = parse_participant (member "from" json);
        to_ = List.filter_map parse_participant (data_items (member "to" json));
        text = non_empty_string (member "message" json);
        attachments = List.filter_map parse_attachment (data_items (member "attachments" json));
        shares = List.filter_map parse_share (data_items (member "shares" json));
        story = parse_story (member "story" json);
        is_unsupported =
          (match member "is_unsupported" json with
          | `Bool b -> b
          | `Null | `Int _ | `Float _ | `String _ | `List _ | `Assoc _ -> false);
      }

(* One unreadable message must not hide the rest of the conversation. *)
let parse_message_opt json =
  match parse_message json with
  | message -> Some message
  | exception Failure _ -> None

let parse_conversation json =
  match non_empty_string (member "id" json) with
  | None -> failwith "conversation without an id"
  | Some id ->
      {
        id;
        updated_time = non_empty_string (member "updated_time" json);
        participants = List.filter_map parse_participant (data_items (member "participants" json));
        messages = List.filter_map parse_message_opt (data_items (member "messages" json));
      }

type messaging_type =
  | Response
  | Human_agent

let send_params ~recipient_id ~text messaging_type =
  let recipient = Yojson.Basic.to_string (`Assoc [ ("id", `String recipient_id) ]) in
  let message = Yojson.Basic.to_string (`Assoc [ ("text", `String text) ]) in
  [ ("recipient", recipient); ("message", message) ]
  @
  match messaging_type with
  | Response -> [ ("messaging_type", "RESPONSE") ]
  | Human_agent -> [ ("messaging_type", "MESSAGE_TAG"); ("tag", "HUMAN_AGENT") ]

let parse_send_response body =
  match Yojson.Basic.from_string body with
  | json -> (
      match non_empty_string (member "message_id" json) with
      | Some id -> Ok id
      | None -> Error "no message_id")
  | exception Yojson.Json_error message -> Error message
