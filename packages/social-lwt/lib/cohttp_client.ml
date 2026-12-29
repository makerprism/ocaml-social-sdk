(** Cohttp Client - HTTP_CLIENT implementation using Cohttp *)

let ( let* ) = Lwt.bind

(** Options for {!Make_with_options}. *)
module type OPTIONS = sig
  (** Deadline for each request, in seconds: connecting, sending, the
      response headers and reading the whole body. [None] waits as long as
      the connection stays open, which is what {!Make} does. On expiry the
      request is cancelled and the error continuation receives
      {!timeout_message}; providers report that as a [Network_error]. *)
  val timeout_seconds : float option
end

(** No deadline: the options {!Make} is built with. *)
module Default_options : OPTIONS = struct
  let timeout_seconds = None
end

(** The error message a timed-out request reports. *)
let timeout_message seconds =
  Printf.sprintf "Request timed out after %gs" seconds

(* The connection never came up (the stage that failed, and why), so no
   request bytes were written. *)
exception Not_connected of string * exn

(* Path and query exactly as [url] spells them, or [None] when [url] holds a
   character a request line cannot carry (a space, raw UTF-8, a stray [%]). *)
let literal_target url =
  let length = String.length url in
  let is_hex index =
    index < length
    && match url.[index] with '0' .. '9' | 'a' .. 'f' | 'A' .. 'F' -> true | _ -> false
  in
  let rec first_of chars index =
    if index >= length || String.contains chars url.[index] then index
    else first_of chars (index + 1)
  in
  let rec sendable index stop =
    index >= stop
    ||
    match url.[index] with
    | '%' -> is_hex (index + 1) && is_hex (index + 2) && sendable (index + 3) stop
    | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' -> sendable (index + 1) stop
    | c -> String.contains "-._~!$&'()*+,;=:@/?" c && sendable (index + 1) stop
  in
  let authority_start =
    match String.index_opt url ':' with
    | Some colon when colon + 2 < length && url.[colon + 1] = '/' && url.[colon + 2] = '/' ->
        Some (colon + 3)
    | Some _ | None -> None
  in
  Option.bind authority_start (fun authority ->
      let start = first_of "/?#" authority in
      let stop = first_of "#" start in
      if not (sendable start stop) then None
      else
        let target = String.sub url start (stop - start) in
        Some (if String.starts_with ~prefix:"/" target then target else "/" ^ target))

(** The request target sent for [url]. A caller's percent-encoding goes out
    untouched: [Uri] decodes [%3A], [%28] or [%2C] in a path back to the bare
    character, and LinkedIn's Rest.li answers a bare URN with 400 "Syntax
    exception in path variables". A URL that is not fully encoded is encoded
    by [Uri]. *)
let request_target url =
  match literal_target url with
  | Some target -> target
  | None -> Uri.path_and_query (Uri.of_string url)

(** Cohttp-based HTTP client that implements the CPS interface, with a
    per-request deadline from [Options]. *)
module Make_with_options (Options : OPTIONS) = struct
  (** Convert Cohttp response to our response type *)
  let to_response resp body_str =
    let status = Cohttp.Response.status resp |> Cohttp.Code.code_of_status in
    let headers = Cohttp.Header.to_list (Cohttp.Response.headers resp) in
    { Social_core.status; headers; body = body_str }

  (* A failure before the connection was up (name resolution, TCP connect,
     TLS handshake) proves no request bytes were written. Anything later (a
     timeout, a reset after connecting) may come after the request went
     out. *)
  let error_message ~deadline exn =
    match deadline, exn with
    | Some seconds, Lwt_unix.Timeout -> timeout_message seconds
    | (Some _ | None), Not_connected (stage, cause) ->
        Social_transport_failure.not_sent_message
          (Printf.sprintf "%s failed: %s" stage (Printexc.to_string cause))
    | (Some _ | None), _ -> Printexc.to_string exn

  (* [on_success] runs inside the handler, as it always has: an exception
     it raises reaches [on_error]. *)
  let run request on_success on_error =
    let deadline = Options.timeout_seconds in
    Lwt.catch
      (fun () ->
        let* resp, body_str =
          match deadline with
          | None -> request ()
          | Some seconds -> Lwt_unix.with_timeout seconds request
        in
        Lwt.return (on_success (to_response resp body_str)))
      (fun exn -> Lwt.return (on_error (error_message ~deadline exn)))

  (* A connection still being set up when the deadline cancels us is closed
     once it is up. *)
  let connect ~ctx endpoint =
    let connecting =
      Lwt.apply (fun () -> Cohttp_lwt_unix.Net.connect_endp ~ctx endpoint) ()
    in
    Lwt.catch
      (fun () -> Lwt.protected connecting)
      (function
        | Lwt.Canceled ->
            Lwt.on_success connecting (fun (_, ic, oc) -> Cohttp_lwt_unix.Net.close ic oc);
            Lwt.fail Lwt.Canceled
        | cause -> Lwt.fail (Not_connected ("connect", cause)))

  (* One request and its whole response. Written here because Cohttp's
     [Connection.call] only takes a [Uri.t], which cannot carry the caller's
     encoding (see {!request_target}). *)
  let exchange ~headers ~body meth url ic oc =
    let module Request = Cohttp_lwt_unix.Request in
    let module Response = Cohttp_lwt_unix.Response in
    let encoding =
      match Cohttp.Header.get_transfer_encoding headers with
      | Cohttp.Transfer.Unknown -> Cohttp.Transfer.Fixed (Int64.of_int (String.length body))
      | (Cohttp.Transfer.Fixed _ | Cohttp.Transfer.Chunked) as chosen -> chosen
    in
    let request =
      { (Request.make ~encoding ~meth ~headers (Uri.of_string url)) with
        resource = request_target url }
    in
    let write_body writer =
      if body = "" then Lwt.return_unit else Request.write_body writer body
    in
    (* Read while still writing: a server may refuse a large upload before it
       has taken all of it, and that answer is the one worth reporting. *)
    let writing =
      Lwt.catch
        (fun () -> Lwt.map Result.ok (Request.write ~flush:true write_body request oc))
        (fun cause -> Lwt.return (Error cause))
    in
    let* response = Response.read ic in
    match response with
    | `Eof -> (
        let* written = writing in
        match written with
        | Error cause -> Lwt.fail cause
        | Ok () -> Lwt.fail_with "connection closed before a response")
    | `Invalid reason -> Lwt.fail_with ("unreadable response: " ^ reason)
    | `Ok response -> (
        match Response.has_body response with
        | `No -> Lwt.return (response, "")
        | `Yes | `Unknown ->
            let reader = Response.make_body_reader response ic in
            let received = Buffer.create 4096 in
            let rec read () =
              let* chunk = Response.read_body_chunk reader in
              match chunk with
              | Cohttp.Transfer.Chunk part ->
                  Buffer.add_string received part;
                  read ()
              | Cohttp.Transfer.Final_chunk part ->
                  Buffer.add_string received part;
                  Lwt.return_unit
              | Cohttp.Transfer.Done -> Lwt.return_unit
            in
            let* () = read () in
            Lwt.return (response, Buffer.contents received))

  (* Protected so cancellation reaches our finalizer at once, including when
     the peer stalls before headers or mid-body. *)
  let owned_request ~headers ?(body = "") meth url () =
    let ctx = Lazy.force Cohttp_lwt_unix.Net.default_ctx in
    let* endpoint =
      Lwt.catch
        (fun () -> Cohttp_lwt_unix.Net.resolve ~ctx (Uri.of_string url))
        (fun cause -> Lwt.fail (Not_connected ("name resolution", cause)))
    in
    let* _, ic, oc = connect ~ctx endpoint in
    Lwt.finalize
      (fun () -> Lwt.protected (exchange ~headers ~body meth url ic oc))
      (fun () -> Cohttp_lwt_unix.Net.close ic oc; Lwt.return_unit)

  let header_of_option = function
    | Some h -> Cohttp.Header.of_list h
    | None -> Cohttp.Header.init ()

  let get ?headers url on_success on_error =
    let headers = header_of_option headers in
    ignore
      (run
         (owned_request ~headers `GET url)
         on_success on_error)

  let post ?headers ?body url on_success on_error =
    let headers = header_of_option headers in
    Lwt.async (fun () ->
      run
        (owned_request ~headers ?body `POST url)
        on_success on_error)

  let post_multipart ?headers ~parts url on_success on_error =
    (* Generate boundary *)
    let boundary = Printf.sprintf "----Boundary%d" (Random.int 1000000) in

    (* Build multipart body *)
    let build_part (part : Social_core.multipart_part) =
      let content_disposition =
        match part.filename with
        | Some fname -> Printf.sprintf "Content-Disposition: form-data; name=\"%s\"; filename=\"%s\"\r\n" part.name fname
        | None -> Printf.sprintf "Content-Disposition: form-data; name=\"%s\"\r\n" part.name
      in
      let content_type =
        match part.content_type with
        | Some ct -> Printf.sprintf "Content-Type: %s\r\n" ct
        | None -> ""
      in
      Printf.sprintf "--%s\r\n%s%s\r\n%s\r\n" boundary content_disposition content_type part.content
    in

    let body_parts = List.map build_part parts in
    let body_str = String.concat "" body_parts ^ Printf.sprintf "--%s--\r\n" boundary in

    (* Set headers *)
    let headers = match headers with
      | Some h -> h
      | None -> []
    in
    let headers = ("Content-Type", Printf.sprintf "multipart/form-data; boundary=%s" boundary) :: headers in
    let headers = Cohttp.Header.of_list headers in

    Lwt.async (fun () ->
      run
        (owned_request ~headers ~body:body_str `POST url)
        on_success on_error)

  let put ?headers ?body url on_success on_error =
    let headers = header_of_option headers in
    Lwt.async (fun () ->
      run
        (owned_request ~headers ?body `PUT url)
        on_success on_error)

  let delete ?headers url on_success on_error =
    let headers = header_of_option headers in
    Lwt.async (fun () ->
      run
        (owned_request ~headers `DELETE url)
        on_success on_error)
end

(** Cohttp-based HTTP client without a request deadline. *)
module Make = Make_with_options (Default_options)

(* Both clients must keep satisfying the interface providers take. *)
module _ : Social_core.HTTP_CLIENT = Make
module _ (Options : OPTIONS) : Social_core.HTTP_CLIENT = Make_with_options (Options)
