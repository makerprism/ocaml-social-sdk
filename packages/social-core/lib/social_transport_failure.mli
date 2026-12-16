(** Whether a failed HTTP request reached the server.

    {!Social_core.HTTP_CLIENT} reports a transport failure as a string. For
    an idempotent request that is enough, but a write that is not
    idempotent (creating a post) needs one more fact: did the request leave
    this machine? A request refused at connect time, or whose host name did
    not resolve, provably did not, so retrying it cannot apply it twice. A
    timeout or a reset after connecting says nothing either way.

    An HTTP client states "never sent" by building its error message with
    {!not_sent_message}; providers read it back with {!classify}. A client
    that never does (a custom one, a test mock) has all its failures
    classified [Maybe_sent], the safe reading. [Cohttp_client] in
    social-lwt does it for refused or unreachable connections and failed
    name resolution. *)

type t =
  | Not_sent of string
      (** The request never reached the server; the message without the
          marker. Safe to retry. *)
  | Maybe_sent of string
      (** The request may have reached the server before the failure (or
          the client did not say). *)

(** The error message an HTTP client passes to its error continuation when
    the request provably never left: [message] with a fixed marker in
    front, which {!classify} recognises. *)
val not_sent_message : string -> string

(** Reads a transport error message back. Only a message built with
    {!not_sent_message} is [Not_sent]. *)
val classify : string -> t
