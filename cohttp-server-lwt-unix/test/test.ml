open Lwt.Syntax

let expected_response = "shutdown received"

(* The chunks of the stream of /stream: an empty one must not end the body. *)
let stream_chunks = [ "bo"; ""; "dy" ]

let http_server =
  let module Context = Cohttp_server_lwt_unix.Context in
  let module Body = Cohttp_server_lwt_unix.Body in
  Cohttp_server_lwt_unix.create (fun ctx ->
      let* () = Context.discard_body ctx in
      let req = Context.request ctx in
      let resp = Http.Response.make () in
      match Http.Request.resource req with
      | "/shutdown" -> Context.respond ctx resp (Body.string expected_response)
      | "/chunked" ->
          Context.respond ctx resp
            (Body.string ~encoding:Body.Encoding.chunked "body")
      | "/stream" ->
          let chunks = ref stream_chunks in
          let next () =
            match !chunks with
            | [] -> Lwt.return_none
            | base :: rest ->
                chunks := rest;
                Lwt.return_some
                  { Body.Substring.base; pos = 0; len = String.length base }
          in
          Context.respond ctx resp (Body.stream next)
      | _ -> assert false)

let fname = "test-lwt-unix"
let delete_socket () = try Unix.unlink fname with Unix.Unix_error _ -> ()

let server () =
  delete_socket ();
  let sockaddr = Unix.ADDR_UNIX fname in
  Lwt_io.establish_server_with_client_address sockaddr (fun _ conn ->
      Cohttp_server_lwt_unix.handle_connection http_server conn)

let client server =
  let ctx =
    let resolver =
      Resolver_lwt.init
        ~service:(fun _ ->
          Lwt.return_some { Resolver.name = "http"; port = 80; tls = false })
        ~rewrites:
          [ ("localhost", fun _ _ -> Lwt.return (`Unix_domain_socket fname)) ]
        ()
    in
    Cohttp_lwt_unix.Net.init ~resolver ()
  in
  (* Fails with [Lwt_unix.Timeout] if the client does not find the end of the
     body. *)
  let get path =
    let uri = Uri.of_string ("http://localhost" ^ path) in
    Lwt_unix.with_timeout 5. (fun () ->
        let* _, body = Cohttp_lwt_unix.Client.call ~ctx `GET uri in
        Cohttp_lwt.Body.to_string body)
  in
  (* Chunked responses end with the last chunk. *)
  let* body = get "/chunked" in
  assert (String.equal body "body");
  let* body = get "/stream" in
  assert (String.equal body "body");
  let* body = get "/shutdown" in
  assert (String.equal body expected_response);
  Lwt_io.shutdown_server server

let () =
  at_exit delete_socket;
  Lwt_main.run
    (let* server = server () in
     client server)
