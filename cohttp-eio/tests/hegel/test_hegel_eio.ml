open Cohttp_hegel
module Server = Cohttp_eio.Server
module Client = Cohttp_eio.Client
module Handler = Server_suite.Handler

let read_all flow = Eio.Buf_read.(parse_exn take_all) flow ~max_size:max_int

(* A flow that yields these pieces one at a time, and does not reveal their
   total length. *)
module Pieces = struct
  type t = string list ref

  let read_methods = []

  let rec single_read t buf =
    match !t with
    | [] -> raise End_of_file
    | "" :: rest ->
        t := rest;
        single_read t buf
    | s :: rest ->
        let s, later = String.cut_first (Cstruct.length buf) s in
        Cstruct.blit_from_string s 0 buf 0 (String.length s);
        t := later :: rest;
        String.length s
end

let stream pieces =
  Eio.Resource.T (ref pieces, Eio.Flow.Pi.source (module Pieces))

let serve path =
  let callback _conn req body =
    let body = if Handler.reads_body req then read_all body else "" in
    match Handler.reply req body with
    | `String body -> Server.respond_string ~status:`OK ~body ()
    | `Stream pieces -> Server.respond ~status:`OK ~body:(stream pieces) ()
  in
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let socket = Eio.Net.listen env#net ~sw ~backlog:128 (`Unix path) in
  Server.run socket (Server.make ~callback ()) ~on_error:ignore

(* The switch closes the connection, so there is nothing to wait for. *)
let run ~finished:_ (call : Client_suite.call) =
  let body =
    if call.chunked then stream call.pieces
    else Cohttp_eio.Body.of_string (String.concat "" call.pieces)
  in
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let client = Client.make ~https:None env#net in
  let res, body =
    Client.call client ~sw ~headers:call.headers ~body ~chunked:call.chunked
      call.meth (Uri.of_string call.uri)
  in
  (res, read_all body)

let () =
  let server = Server_suite.tests ~name:"eio" serve in
  Alcotest.run "cohttp-eio properties"
    [ server; Client_suite.tests ~name:"eio" run ]
