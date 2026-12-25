(* Properties of a backend's client. A thread plays the server on a loopback
   socket, and the client runs in the main thread. *)

open Hegel

type call = {
  meth : Http.Method.t;
  uri : string;
  headers : Http.Header.t;
  chunked : bool;  (** Send the body as a stream of unknown length. *)
  pieces : string list;
}

(* [run ~finished call] sends one request, reads the whole response and returns
   it with its body, or raises. The client may close the connection in the
   background, so [run] keeps the scheduler going until [finished ()], even
   after an error. *)
type run = finished:(unit -> bool) -> call -> Http.Response.t * string

let listener =
  lazy
    (let fd = Unix.socket ~cloexec:true PF_INET SOCK_STREAM 0 in
     Unix.bind fd (ADDR_INET (Unix.inet_addr_loopback, 0));
     Unix.listen fd 16;
     match Unix.getsockname fd with
     | ADDR_INET (_, port) -> (fd, port)
     | ADDR_UNIX _ -> assert false)

(* Accepts one connection, reads the request, sends [segments], and ends the
   output if [close]. Without [close], a client that waits for the end of the
   connection times out. The client must close the connection when it has the
   response, or has failed to read it. *)
let exchange (run : run) ?(meth = "GET") ?(target = "/r") ?(fields = [])
    ?(chunked = false) ?(pieces = []) ~close segments =
  let fd, port = Lazy.force listener in
  let received = ref None in
  let finished = Atomic.make false in
  let serve () =
    Fun.protect ~finally:(fun () -> Atomic.set finished true) @@ fun () ->
    let peer = Peer.accept fd in
    Unix.setsockopt peer.fd TCP_NODELAY true;
    Fun.protect ~finally:(fun () -> Peer.close peer) @@ fun () ->
    received := Some (Peer.read_message peer);
    Peer.send peer segments;
    if close then Peer.finish_sending peer;
    Peer.expect_closed peer
  in
  let call =
    {
      meth = Http.Method.of_string meth;
      uri = Printf.sprintf "http://127.0.0.1:%d%s" port target;
      headers = Http.Header.of_list fields;
      chunked;
      pieces;
    }
  in
  let reply =
    Peer.while_running serve (fun () ->
        try Ok (run ~finished:(fun () -> Atomic.get finished) call)
        with e -> Error e)
  in
  (Option.get !received, reply)

let ok = function
  | Ok r -> r
  | Error e -> failwith ("the client failed: " ^ Printexc.to_string e)

let check tc r ~body reply =
  let res, got = ok reply in
  Property.same_response tc r res;
  Property.same tc "body" body got

let responses run tc =
  let interim = draw tc ~label:"interim" (lists Gen.interim ~max_size:2 ()) in
  let r = draw tc ~label:"response" Gen.response in
  let segments =
    Gen.cut tc (Wire.concat Wire.render_response (interim @ [ r ]))
  in
  let close = match r.rbody with Until_close _ -> true | _ -> false in
  check tc r ~body:(Wire.content r.rbody) (snd (exchange run ~close segments))

(* The framing fields describe the response to GET. No body follows. *)
let head run tc =
  let r = draw tc ~label:"response" Gen.response in
  let segments = Gen.cut tc (Wire.render_response_head r) in
  check tc r ~body:"" (snd (exchange run ~meth:"HEAD" ~close:false segments))

let truncated part run tc =
  let r = draw tc ~label:"response" Gen.response in
  let wire =
    Gen.truncated tc part (fun rbody ->
        Wire.render_response_head { r with status = 200; rbody })
  in
  match exchange run ~close:true (Gen.cut tc wire) with
  | _, Error _ -> ()
  | _, Ok (_, body) -> failwith (Printf.sprintf "returned the body %S" body)

let requests run tc =
  let field =
    tuples2
      (Gen.choice [ "X-A"; "x-a"; "X-B"; "Accept" ])
      (Gen.choice [ ""; "a"; "a, b"; "a:b" ])
  in
  let fields = draw tc ~label:"fields" (lists field ~max_size:4 ()) in
  let pieces = draw tc ~label:"pieces" (lists Gen.payload ~max_size:4 ()) in
  let chunked = draw tc ~label:"chunked" (booleans ()) in
  let meth = draw tc ~label:"method" (Gen.choice [ "POST"; "PUT"; "X-A" ]) in
  let target =
    draw tc ~label:"target" (Gen.choice [ "/"; "/a%20b"; "/a?b=c&d" ])
  in
  let received, reply =
    exchange run ~meth ~target ~fields ~chunked ~pieces ~close:false
      [ "HTTP/1.1 200 OK\r\nContent-Length: 2\r\n\r\nok" ]
  in
  Property.same tc "reply" "ok" (snd (ok reply));
  require tc ~msg:"request line" (received.start = [ meth; target; "HTTP/1.1" ]);
  Property.same tc "body" (String.concat "" pieces) received.content;
  let sent = List.map (fun (k, v) -> (String.lowercase_ascii k, v)) fields in
  let kept =
    List.filter (fun (k, _) -> List.mem_assoc k sent) received.fields
  in
  Property.same tc "fields" (Wire.show_pairs sent) (Wire.show_pairs kept);
  require tc ~msg:"Host" (Peer.get received "host" <> None)

let tests ~name run =
  Property.group ~suite:(name ^ " client") ~setup:Peer.setup "client"
    [
      ("responses", responses run);
      ("HEAD", head run);
      ("requests", requests run);
      ("truncated head", truncated `Head run);
      ("truncated body", truncated `Body run);
      ("truncated zero chunk size", truncated `Zero_size run);
    ]
