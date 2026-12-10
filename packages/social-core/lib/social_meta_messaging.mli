(** Direct messages on Meta: the typed shape of the Conversations API and the
    Send API, shared by Instagram (Instagram Login and Unified Login) and
    Facebook Page (Messenger) clients.

    The requests live in the provider packages
    ([Social_instagram_standalone_v25] [get_conversations_page_detailed] /
    [send_message_detailed], [Social_facebook_graph_v25]
    [get_page_conversations_page_detailed] / [send_page_message_detailed]);
    this module is pure.

    Platform facts the types follow:
    - {{:https://developers.facebook.com/documentation/business-messaging/messenger-platform/conversations}
      Conversations API}: [GET /{id}/conversations?platform=instagram|messenger]
      lists conversations with [updated_time] (time of the latest message),
      newest first. "You can only get details about the 20 most recent
      messages in the conversation." Requests-folder conversations inactive
      for 30 days are not returned.
    - {{:https://developers.facebook.com/docs/graph-api/reference/message/}
      Message node}: [id], [created_time], [from], [to], [message] (text,
      empty when none), [attachments] ([image_data], [video_data],
      [file_url], [name]), [shares] (posts and reels; only the media URL),
      [story] (a story mention or a reply to a story), [is_unsupported]
      (returned only when [true]). [from.username] is Instagram only,
      [from.name] Messenger only.
    - {{:https://developers.facebook.com/documentation/instagram-platform/instagram-api-with-instagram-login/messaging-api}
      Send API}: [POST /{id}/messages] with [recipient={"id":...}] and
      [message={"text":...}]. A business may only answer a person who wrote
      first, inside the standard messaging window (24 hours for most user
      actions), or within 7 days with the [HUMAN_AGENT] tag when the app has
      the Human Agent feature
      ({{:https://developers.facebook.com/documentation/business-messaging/messenger-platform/policy}policy}). *)

(** Which inbox a conversations request reads ([platform] query parameter). *)
type inbox =
  | Instagram
  | Messenger

val string_of_inbox : inbox -> string

(** A person or account in a conversation. *)
type participant = {
  id : string;
  username : string option;  (** Instagram only *)
  name : string option;  (** Messenger only *)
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
      (** Audio, PDF and other files: Meta gives a [file_url] only. *)

(** A shared post or reel: only a link, or only the media URL. *)
type share = {
  link : string option;
  name : string option;
}

(** The story a message is about. The link is a CDN URL that stops working
    when the story expires (24 hours) or is deleted; Meta forbids storing
    the media itself
    ({{:https://developers.facebook.com/documentation/business-messaging/instagram-messaging/features/story-mention}story mention}). *)
type story =
  | Story_mention of { link : string option; story_id : string option }
  | Story_reply of { link : string option; story_id : string option }

type message = {
  id : string;
  created_time : string option;  (** ISO 8601, e.g. ["2026-12-10T09:12:44+0000"] *)
  from : participant option;
  to_ : participant list;
  text : string option;  (** [None] when the message has no text *)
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
      (** The newest messages, newest first, as many as [messages_limit] in
          {!conversation_fields}. *)
}

(** Most messages whose details Meta returns per conversation. *)
val max_readable_messages : int

(** The fields read from a message. *)
val message_fields : string

(** [id,updated_time,participants,messages.limit(n){<message_fields>}] with
    [n] clamped to 1..{!max_readable_messages}. *)
val conversation_fields : messages_limit:int -> string

(** Raises [Failure] when the item has no string [id]; every other field is
    optional, and an unreadable optional part is left out. *)
val parse_conversation : Yojson.Basic.t -> conversation

val parse_message : Yojson.Basic.t -> message

(** How a message is sent, inside or outside the standard window. *)
type messaging_type =
  | Response  (** Within the standard messaging window. *)
  | Human_agent
      (** [MESSAGE_TAG] with [HUMAN_AGENT]: a person answers within 7 days
          of the last user message. Needs Meta's Human Agent feature. *)

(** Form parameters of a text message to [recipient_id]: [recipient],
    [message] (JSON) and [messaging_type] (plus [tag] for
    [Human_agent]). *)
val send_params :
  recipient_id:string -> text:string -> messaging_type -> (string * string) list

(** The id of a sent message ([message_id] in the answer). *)
val parse_send_response : string -> (string, string) result
