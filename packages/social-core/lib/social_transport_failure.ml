type t = Not_sent of string | Maybe_sent of string

(* Readable on its own when a consumer just logs the message. *)
let marker = "Request not sent: "

let not_sent_message message = marker ^ message

let classify message =
  if String.starts_with ~prefix:marker message then
    let length = String.length marker in
    Not_sent (String.sub message length (String.length message - length))
  else Maybe_sent message
