(* Cohttp_client against local sockets: a server that answers, and one that
   accepts the connection but never responds. *)

let ( let* ) = Lwt.bind

let localhost = Unix.inet_addr_loopback

(* A listening socket on an ephemeral port. *)
let listen () =
  let fd = Lwt_unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Lwt_unix.setsockopt fd Unix.SO_REUSEADDR true;
  let* () = Lwt_unix.bind fd (Unix.ADDR_INET (localhost, 0)) in
  Lwt_unix.listen fd 8;
  let port =
    match Lwt_unix.getsockname fd with
    | Unix.ADDR_INET (_, port) -> port
    | Unix.ADDR_UNIX _ -> failwith "expected an inet socket"
  in
  Lwt.return (fd, Printf.sprintf "http://127.0.0.1:%d/" port)

(* Answers one request with [200 ok] after reading its headers. *)
let serve_once fd =
  let* client, _ = Lwt_unix.accept fd in
  let ic = Lwt_io.of_fd ~mode:Lwt_io.input client in
  let oc = Lwt_io.of_fd ~mode:Lwt_io.output client in
  let rec read_headers () =
    let* line = Lwt_io.read_line ic in
    if String.trim line = "" then Lwt.return_unit else read_headers ()
  in
  let* () = read_headers () in
  let* () =
    Lwt_io.write oc
      "HTTP/1.1 200 OK\r\nContent-Length: 2\r\nConnection: close\r\n\r\nok"
  in
  let* () = Lwt_io.flush oc in
  Lwt_unix.close client

(* Runs one CPS request and returns its outcome. *)
let request get url =
  let outcome, resolve = Lwt.wait () in
  get url
    (fun (response : Social_core.response) ->
      Lwt.wakeup_later resolve (Ok response))
    (fun err -> Lwt.wakeup_later resolve (Error err));
  outcome

module Fast = Social_lwt.Cohttp_client.Make_with_options (struct
  let timeout_seconds = Some 0.3
end)

let test_timeout_fires_on_a_silent_server () =
  Lwt_main.run
    (let* fd, url = listen () in
     let started = Unix.gettimeofday () in
     let* outcome = request (fun url -> Fast.get url) url in
     let elapsed = Unix.gettimeofday () -. started in
     let* () = Lwt_unix.close fd in
     (match outcome with
      | Error msg ->
          assert (msg = Social_lwt.Cohttp_client.timeout_message 0.3);
          assert (msg = "Request timed out after 0.3s")
      | Ok _ -> failwith "a silent server must time out");
     assert (elapsed < 5.0);
     print_endline "ok: request deadline fires on a silent server";
     Lwt.return_unit)

let test_response_within_deadline () =
  Lwt_main.run
    (let* fd, url = listen () in
     let server = serve_once fd in
     let* outcome = request (fun url -> Fast.post ~body:"x" url) url in
     let* () = server in
     let* () = Lwt_unix.close fd in
     (match outcome with
      | Ok response ->
          assert (response.status = 200);
          assert (response.body = "ok")
      | Error msg -> failwith ("unexpected error: " ^ msg));
     print_endline "ok: response within the deadline is delivered";
     Lwt.return_unit)

let test_default_client_has_no_deadline () =
  Lwt_main.run
    (let* fd, url = listen () in
     let server = serve_once fd in
     let* outcome =
       request (fun url -> Social_lwt.Cohttp_client.Make.get url) url
     in
     let* () = server in
     let* () = Lwt_unix.close fd in
     (match outcome with
      | Ok response -> assert (response.body = "ok")
      | Error msg -> failwith ("unexpected error: " ^ msg));
     print_endline "ok: default client still works";
     Lwt.return_unit)

let test_timeout_closes_connection ~send_headers () =
  Lwt_main.run
    (let* fd, url = listen () in
     let server =
       let* client, _ = Lwt_unix.accept fd in
       Lwt.finalize
         (fun () ->
           let ic = Lwt_io.of_fd ~mode:Lwt_io.input client in
           let rec headers () =
             let* line = Lwt_io.read_line ic in
             if String.trim line = "" then Lwt.return_unit else headers ()
           in
           let* () = headers () in
           let* () =
             if send_headers then
               let oc = Lwt_io.of_fd ~mode:Lwt_io.output client in
               let* () = Lwt_io.write oc
                 "HTTP/1.1 200 OK\r\nContent-Length: 100\r\n\r\nx" in
               Lwt_io.flush oc
             else Lwt.return_unit
           in
           let* remaining = Lwt_io.read ic in
           assert (remaining = "");
           Lwt.return_unit)
         (fun () -> Lwt_unix.close client)
     in
     Lwt.finalize
       (fun () ->
         let* outcome = request (fun url -> Fast.get url) url in
         (match outcome with
          | Error msg -> assert (msg = "Request timed out after 0.3s")
          | Ok _ -> failwith "stall must time out");
         Lwt_unix.with_timeout 1.0 (fun () -> server))
       (fun () -> Lwt_unix.close fd))

(* A port nothing listens on: bind an ephemeral port, then close it. *)
let closed_port_url () =
  let* fd, url = listen () in
  let* () = Lwt_unix.close fd in
  Lwt.return url

let test_refused_connection_is_not_sent () =
  Lwt_main.run
    (let* url = closed_port_url () in
     let* outcome = request (fun url -> Fast.post ~body:"x" url) url in
     (match outcome with
      | Error msg ->
          (match Social_transport_failure.classify msg with
           | Social_transport_failure.Not_sent _ -> ()
           | Social_transport_failure.Maybe_sent other ->
               failwith ("a refused connect must be not-sent: " ^ other))
      | Ok _ -> failwith "nothing listens on the port");
     print_endline "ok: a refused connection is reported as never sent";
     Lwt.return_unit)

(* Cohttp never fails a request queued on a connection whose connect
   failed; without a deadline that request used to hang forever. *)
let test_refused_connection_fails_without_deadline () =
  Lwt_main.run
    (let* url = closed_port_url () in
     let* outcome =
       Lwt_unix.with_timeout 5.0 (fun () ->
           request (fun url -> Social_lwt.Cohttp_client.Make.post ~body:"x" url) url)
     in
     (match outcome with
      | Error _ -> ()
      | Ok _ -> failwith "nothing listens on the port");
     print_endline "ok: a refused connection fails promptly without a deadline";
     Lwt.return_unit)

let test_unresolvable_host_is_not_sent () =
  Lwt_main.run
    (let* outcome =
       request (fun url -> Fast.post ~body:"x" url) "http://host.invalid/"
     in
     (match outcome with
      | Error msg ->
          (match Social_transport_failure.classify msg with
           | Social_transport_failure.Not_sent _ -> ()
           | Social_transport_failure.Maybe_sent other ->
               failwith ("a failed name lookup must be not-sent: " ^ other))
      | Ok _ -> failwith ".invalid never resolves");
     print_endline "ok: an unresolvable host is reported as never sent";
     Lwt.return_unit)

(* The request went out and nothing came back: that must stay "maybe sent". *)
let test_timeout_is_maybe_sent () =
  Lwt_main.run
    (let* fd, url = listen () in
     let* outcome = request (fun url -> Fast.post ~body:"x" url) url in
     let* () = Lwt_unix.close fd in
     (match outcome with
      | Error msg ->
          (match Social_transport_failure.classify msg with
           | Social_transport_failure.Maybe_sent _ -> ()
           | Social_transport_failure.Not_sent _ ->
               failwith "a timeout after connecting may have been sent")
      | Ok _ -> failwith "a silent server must time out");
     print_endline "ok: a timeout is reported as maybe sent";
     Lwt.return_unit)

(* Answers one request and returns its request line and body. *)
let record_once ?(response = "HTTP/1.1 200 OK\r\nContent-Length: 2\r\n\r\nok") fd =
  let* client, _ = Lwt_unix.accept fd in
  let ic = Lwt_io.of_fd ~mode:Lwt_io.input client in
  let oc = Lwt_io.of_fd ~mode:Lwt_io.output client in
  let* request_line = Lwt_io.read_line ic in
  let rec read_headers length =
    let* line = Lwt_io.read_line ic in
    match String.split_on_char ':' (String.lowercase_ascii (String.trim line)) with
    | [ "" ] -> Lwt.return length
    | [ "content-length"; value ] -> read_headers (int_of_string (String.trim value))
    | _ -> read_headers length
  in
  let* length = read_headers 0 in
  let body = Bytes.create length in
  let* () = Lwt_io.read_into_exactly ic body 0 length in
  let* () = Lwt_io.write oc response in
  let* () = Lwt_io.close oc in
  Lwt.return (String.trim request_line, Bytes.to_string body)

let exchange ?response send path =
  Lwt_main.run
    (let* fd, base = listen () in
     let recorded = record_once ?response fd in
     let* outcome = request send (String.sub base 0 (String.length base - 1) ^ path) in
     let* recorded = recorded in
     let* () = Lwt_unix.close fd in
     match outcome with
     | Ok response -> Lwt.return (recorded, response)
     | Error message -> failwith message)

(* LinkedIn answers a decoded URN with 400 "Syntax exception in path
   variables", so the encoding has to survive to the wire. *)
let test_request_target_keeps_its_encoding () =
  let sent path = fst (fst (exchange (fun url -> Fast.get url) path)) in
  let check path target =
    let line = sent path in
    if line <> "GET " ^ target ^ " HTTP/1.1" then failwith (path ^ " went out as " ^ line)
  in
  let comments = "/rest/socialActions/urn%3Ali%3Acomment%3A%28urn%3Ali%3Aactivity%3A1%2C2%29/comments?start=0" in
  check comments comments;
  check "/rest/x?ids=List(urn%3Ali%3Ashare%3A1)" "/rest/x?ids=List(urn%3Ali%3Ashare%3A1)";
  check "" "/";
  check "?a=1#part" "/?a=1";
  check "/a b?q=\xc3\xbc" "/a%20b?q=%C3%BC";
  check "/50%?q=1" "/50%25?q=1";
  print_endline "ok: the request target keeps the caller's encoding"

let test_bodies () =
  let big = String.init 300_000 (fun index -> Char.chr (index mod 256)) in
  let (line, received), response = exchange (fun url -> Fast.post ~body:big url) "/up" in
  assert (line = "POST /up HTTP/1.1" && received = big && response.Social_core.body = "ok");
  let body_of response = (snd (exchange ~response (fun url -> Fast.get url) "/")).Social_core.body in
  assert (body_of "HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\n3\r\nabc\r\n2\r\nde\r\n0\r\n\r\n" = "abcde");
  assert (body_of "HTTP/1.1 200 OK\r\nConnection: close\r\n\r\nuntil close" = "until close");
  let _, empty = exchange ~response:"HTTP/1.1 204 No Content\r\n\r\n" (fun url -> Fast.delete url) "/x" in
  assert (empty.Social_core.status = 204 && empty.Social_core.body = "");
  print_endline "ok: fixed, chunked, unbounded and empty bodies"

(* The server answers after the headers and never reads the upload. *)
let test_early_refusal_of_a_large_upload () =
  Lwt_main.run
    (let* fd, url = listen () in
     let server =
       let* client, _ = Lwt_unix.accept fd in
       let oc = Lwt_io.of_fd ~mode:Lwt_io.output ~close:Lwt.return client in
       let* () = Lwt_io.write oc "HTTP/1.1 413 Too Large\r\nContent-Length: 3\r\n\r\nbig" in
       let* () = Lwt_io.flush oc in
       Lwt.return client
     in
     let* outcome = request (fun url -> Fast.post ~body:(String.make 20_000_000 'x') url) url in
     let* client = server in
     let* () = Lwt_unix.close client in
     let* () = Lwt_unix.close fd in
     (match outcome with
      | Ok response -> assert (response.Social_core.status = 413 && response.Social_core.body = "big")
      | Error message -> failwith message);
     print_endline "ok: an early refusal of a large upload is delivered";
     Lwt.return_unit)

let () =
  test_early_refusal_of_a_large_upload ();
  test_request_target_keeps_its_encoding ();
  test_bodies ();
  test_refused_connection_is_not_sent ();
  test_refused_connection_fails_without_deadline ();
  test_unresolvable_host_is_not_sent ();
  test_timeout_is_maybe_sent ();
  test_timeout_closes_connection ~send_headers:false ();
  test_timeout_closes_connection ~send_headers:true ();
  test_timeout_fires_on_a_silent_server ();
  test_response_within_deadline ();
  test_default_client_has_no_deadline ();
  print_endline "Cohttp_client tests passed"
