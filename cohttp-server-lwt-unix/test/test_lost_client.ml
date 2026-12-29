(* A client that leaves during a response. This program does not use
   Cohttp_lwt_unix, which also ignores SIGPIPE. *)

open Lwt.Syntax

let fname = "test-lost-client"
let delete_socket () = try Unix.unlink fname with Unix.Unix_error _ -> ()

(* An endless response. *)
let handler ctx =
  let module Body = Cohttp_server_lwt_unix.Body in
  let chunk = { Body.Substring.base = "chunk"; pos = 0; len = 5 } in
  Cohttp_server_lwt_unix.Context.respond ctx (Http.Response.make ())
    (Body.stream (fun () -> Lwt.return_some chunk))

let test server =
  delete_socket ();
  let connection, end_connection = Lwt.wait () in
  let* lwt_server =
    Lwt_io.establish_server_with_client_address (Unix.ADDR_UNIX fname)
      (fun _ conn ->
        let+ () = Cohttp_server_lwt_unix.handle_connection server conn in
        Lwt.wakeup_later end_connection ())
  in
  let client = Lwt_unix.socket Unix.PF_UNIX Unix.SOCK_STREAM 0 in
  let* () = Lwt_unix.connect client (Unix.ADDR_UNIX fname) in
  let request = "GET / HTTP/1.1\r\n\r\n" in
  let* (_ : int) =
    Lwt_unix.write_string client request 0 (String.length request)
  in
  let* (_ : int) = Lwt_unix.read client (Bytes.create 100) 0 100 in
  let* () = Lwt_unix.close client in
  let* () = Lwt_unix.with_timeout 5. (fun () -> connection) in
  Lwt_io.shutdown_server lwt_server

let () =
  at_exit delete_socket;
  (* The default hook would end the program. *)
  Lwt_main.run (test (Cohttp_server_lwt_unix.create handler));
  let errors = ref [] in
  let on_exn exn = errors := exn :: !errors in
  Lwt_main.run (test (Cohttp_server_lwt_unix.create ~on_exn handler));
  match !errors with
  | [ Unix.Unix_error _ ] -> ()
  | errors ->
      List.iter (fun exn -> prerr_endline (Printexc.to_string exn)) errors;
      exit 1
