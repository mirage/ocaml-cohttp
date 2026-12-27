(* Properties of a backend's server. The server runs in a child process and
   the suite talks to it over a Unix domain socket, so the same suite applies
   to every backend and its scheduler. *)

open Hegel

(* The handler that every backend implements. It replies to a request with a
   description of it, so that the suite can see what the handler saw. *)
module Handler = struct
  let describe ~meth ~target ~fields ~body =
    Printf.sprintf "%s %s\n%s\n%s" meth target (Wire.show_pairs fields) body

  let mode (req : Http.Request.t) = Http.Header.get req.headers "x-mode"

  (* Whether to read the body. If not, reply as if it were empty. *)
  let reads_body req = mode req <> Some "ignore"

  (* The pieces include an empty one, which must not end the response. *)
  let reply (req : Http.Request.t) body =
    let s =
      describe
        ~meth:(Http.Method.to_string req.meth)
        ~target:req.resource
        ~fields:(Http.Header.to_list req.headers)
        ~body
    in
    if mode req = Some "stream" then
      let a, b = String.cut_first (String.length s / 2) s in
      `Stream [ a; ""; b ]
    else `String s
end

let with_connection path f =
  let fd = Unix.socket ~cloexec:true PF_UNIX SOCK_STREAM 0 in
  let peer = Peer.make fd in
  Fun.protect
    ~finally:(fun () -> Peer.close peer)
    (fun () ->
      Unix.connect fd (ADDR_UNIX path);
      f peer)

(* [serve path] listens on the Unix domain socket [path] and serves requests
   with [Handler] until the process is killed. Fork before Hegel or a scheduler
   starts a thread. *)
let start fork serve =
  let dir = Filename.temp_dir "cohttp" "hegel" in
  let path = Filename.concat dir "s" in
  let alive, parent = Unix.pipe ~cloexec:true () in
  match fork () with
  | 0 ->
      Unix.close parent;
      (* The pipe closes when the parent exits, even if it was killed. *)
      let wait_for_parent () =
        ignore (Unix.read alive (Bytes.create 1) 0 1);
        (try Sys.remove path with Sys_error _ -> ());
        (try Sys.rmdir dir with Sys_error _ -> ());
        Unix._exit 0
      in
      ignore (Thread.create wait_for_parent ());
      (try serve path
       with e -> prerr_endline ("server: " ^ Printexc.to_string e));
      Unix._exit 1
  | pid ->
      Unix.close alive;
      at_exit (fun () ->
          Unix.close parent;
          ignore (Unix.waitpid [] pid));
      let rec wait_for_server tries =
        try with_connection path ignore
        with Unix.Unix_error _ when tries > 0 ->
          Unix.sleepf 0.01;
          wait_for_server (tries - 1)
      in
      wait_for_server 1000;
      path

let request =
  Gen.build Gen.show_request (fun tc ->
      let r = draw_silent tc Gen.request in
      let mode = draw_silent tc (Gen.choice [ "echo"; "stream"; "ignore" ]) in
      { r with fields = Wire.field "X-Mode" mode :: r.fields })

let expected (r : Wire.request) =
  let ignored = List.mem ("X-Mode", "ignore") (Wire.pairs r.fields) in
  Handler.describe ~meth:r.meth ~target:r.target
    ~fields:Wire.(pairs (all_fields r))
    ~body:(if ignored then "" else Wire.content r.body)

let check_reply tc peer r =
  let m = Peer.read_message peer in
  Peer.expect_status "200" m;
  Property.same tc "reply" (expected r) m.content

(* The replies arrive while the client is still able to send, so the server
   must not wait for the end of the input. *)
let pipelined path tc =
  let rs = draw tc ~label:"requests" (lists request ~max_size:4 ()) in
  let segments = Gen.cut tc (Wire.concat Wire.render_request rs) in
  with_connection path @@ fun peer ->
  Peer.while_running
    (fun () -> Peer.send peer segments)
    (fun () -> List.iter (check_reply tc peer) rs);
  Peer.finish_sending peer;
  Peer.expect_closed peer

(* The server answers a request that ends the connection, and nothing after
   it. *)
let closes path tc =
  let before = draw tc ~label:"before" (lists request ~max_size:2 ()) in
  let r = draw tc ~label:"last" request in
  let last =
    if draw tc ~label:"HTTP/1.0" (booleans ()) then
      (* Chunked coding is not defined for HTTP/1.0. *)
      let body = match r.body with Chunked _ -> Wire.Empty | body -> body in
      { r with minor = 0; body }
    else { r with fields = Wire.field "Connection" "close" :: r.fields }
  in
  let after = draw tc ~label:"after" (lists request ~max_size:1 ()) in
  let answered = before @ [ last ] in
  let wire = Wire.concat Wire.render_request (answered @ after) in
  let segments = Gen.cut tc wire in
  with_connection path @@ fun peer ->
  Peer.while_running
    (fun () -> Peer.send peer segments)
    (fun () ->
      List.iter (check_reply tc peer) answered;
      Peer.expect_closed peer)

(* Sends [bad] after some valid requests. The server answers those, does not
   answer [bad] with success, and closes the connection. *)
let rejects path tc bad =
  let before = draw tc ~label:"before" (lists request ~max_size:2 ()) in
  let segments = Gen.cut tc (Wire.concat Wire.render_request before ^ bad) in
  with_connection path @@ fun peer ->
  Peer.while_running
    (fun () ->
      Peer.send peer segments;
      Peer.finish_sending peer)
    (fun () ->
      List.iter (check_reply tc peer) before;
      match Peer.read_message peer with
      | exception Peer.Closed -> ()
      | { start = _ :: status :: _; _ }
        when status.[0] = '4' || status.[0] = '5' ->
          (* Whatever the server reads next, it must not find a request. *)
          let rest = Peer.to_close peer in
          if String.includes ~affix:"200 OK" rest then
            failwith (Printf.sprintf "served afterwards: %S" rest)
      | m -> failwith (Printf.sprintf "answered with %S" m.content))

let invalid_head path heads tc =
  Property.for_each tc heads (fun head -> rejects path tc (head ^ Gen.smuggled))

let truncated_body path part tc =
  let r = draw tc ~label:"request" Gen.request in
  rejects path tc
    (Gen.truncated tc part (fun body ->
         Wire.render_request_head { r with body }))

let chunked_head mode =
  "POST /r HTTP/1.1\r\nHost: a\r\nX-Mode: "
  ^ mode
  ^ "\r\nTransfer-Encoding: chunked\r\n\r\n"

let malformed_chunks path chunks tc =
  let mode = draw tc ~label:"mode" (Gen.choice [ "echo"; "stream" ]) in
  Property.for_each tc chunks (fun chunk ->
      rejects path tc
        (chunked_head mode ^ "1\r\na\r\n" ^ chunk ^ "\r\n\r\n" ^ Gen.smuggled))

(* Nothing after a malformed chunk or trailer is another request. The server may
   answer the first one here: its handler does not read the body, or has read
   all of it before the trailer. *)
let no_smuggling path ~mode bodies tc =
  let cut = Gen.cut tc in
  Property.for_each tc bodies @@ fun body ->
  with_connection path @@ fun peer ->
  Peer.send peer (cut (chunked_head mode ^ body ^ Gen.smuggled));
  Peer.finish_sending peer;
  let rec go () =
    match Peer.read_message peer with
    | exception Peer.Closed -> ()
    | m when String.starts_with ~prefix:"GET /smuggled" m.content ->
        failwith "served the smuggled request"
    | _ -> go ()
  in
  go ()

let malformed_trailer path =
  no_smuggling path ~mode:"echo" (List.map (( ^ ) "0\r\n") Gen.invalid_trailers)

let unread_malformed_chunks path =
  no_smuggling path ~mode:"ignore"
    (List.map (fun l -> "1\r\na\r\n" ^ l ^ "\r\n\r\n") Gen.invalid_sizes)

(* The client sends the body only after an interim response. *)
let expect_continue path tc =
  let r = draw tc ~label:"request" request in
  let body = draw tc ~label:"body" Gen.chunked in
  let fields = Wire.field "Expect" "100-continue" :: r.fields in
  let r = { r with body; fields } in
  with_connection path @@ fun peer ->
  Peer.send peer [ Wire.render_request_head r ];
  Peer.expect_status "100" (Peer.read_head peer);
  Peer.while_running
    (fun () -> Peer.send peer [ Wire.render_body body ])
    (fun () -> check_reply tc peer r)

(* [fork] is for a scheduler whose state must not be shared with a child. *)
let tests ?(fork = Unix.fork) ~name serve =
  let path = start fork serve in
  Property.group ~suite:(name ^ " server") ~setup:Peer.setup "server"
    [
      ("pipelined requests", pipelined path);
      ("closes after the last request", closes path);
      ("invalid head", invalid_head path Gen.invalid_heads);
      ("truncated body", truncated_body path `Body);
      ("truncated zero chunk size", truncated_body path `Zero_size);
      ( "malformed chunks",
        malformed_chunks path ([ "1\r\nab"; "1\r\na0" ] @ Gen.invalid_sizes) );
      ("malformed chunks that the handler ignores", unread_malformed_chunks path);
      ("malformed trailer", malformed_trailer path);
      ("100 Continue", expect_continue path);
    ]
