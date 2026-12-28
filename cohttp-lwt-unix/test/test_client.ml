open Lwt.Infix
open OUnit
open Cohttp
open Cohttp_lwt_unix
module Body = Cohttp_lwt.Body

(* This file implements a key-value store utilising HTTP as RPC-Interface.
 * The URI path is used as key. The body is used as value.
 * The Backend is a Hashtbl.t.
 * The Hashtbl functions translate to HTTP methods as follows:
 * replace -> PUT
 * get -> GET
 * mem -> HEAD
 * remove -> DELETE *)

(* This is the server side. *)
let test_server tests =
  let store = Hashtbl.create ~random:true 8 in
  let spec req body =
    Body.to_string body >>= fun body ->
    let uri = Request.uri req in
    let path = Uri.path uri in
    (match Request.meth req with
      | `PUT ->
          let status =
            if Hashtbl.mem store path then `Created else `No_content
          in
          Hashtbl.replace store path body;
          Server.respond_string ~status ~body:"" ()
      | `DELETE ->
          if Hashtbl.mem store path then (
            Hashtbl.remove store path;
            Server.respond_string ~status:`No_content ~body:"" ())
          else Server.respond_not_found ~uri ()
      | `HEAD ->
          if Hashtbl.mem store path then
            Server.respond_string ~body:"" ~status:`OK ()
          else Server.respond_string ~body:"" ~status:`Not_found ()
      | `GET -> (
          match Hashtbl.find_opt store path with
          | Some body -> Server.respond_string ~status:`OK ~body ()
          | None -> Server.respond_not_found ~uri ())
      | meth ->
          Server.respond_string ~status:`Method_not_allowed
            ~body:("Unsupported method " ^ Code.string_of_method meth)
            ())
    >|= Cohttp_lwt_unix_test.response
  in
  Cohttp_lwt_unix_test.test_server_s ~name:"mutable resources" spec tests

(* Client side of the RPC interface *)
let methods (handler : Cohttp_lwt.S.call) uri =
  let put k v =
    let body = Body.of_string v in
    handler ~body `PUT Uri.(with_path uri k) >>= fun (res, body) ->
    Body.drain_body body >>= fun () ->
    match Response.status res with
    | `Created | `No_content | `OK -> Lwt.return_unit
    | _ -> failwith "put failed"
  and get k =
    handler `GET Uri.(with_path uri k) >>= fun (res, body) ->
    match Response.status res with
    | `OK | `No_content -> Body.to_string body
    | _ -> Body.drain_body body >>= fun () -> raise Not_found
  and delete k =
    handler `DELETE Uri.(with_path uri k) >>= fun (res, body) ->
    Body.drain_body body >>= fun () ->
    match Response.status res with
    | `OK | `No_content -> Lwt.return_unit
    | _ -> raise Not_found
  and mem k =
    handler `HEAD Uri.(with_path uri k) >>= fun (res, body) ->
    Body.drain_body body >|= fun () ->
    match Response.status res with `OK | `No_content -> true | _ -> false
  in
  (put, get, delete, mem)

(* Use the key-value store implemented above to store a map of numbers 0-6 to
 * corresponding days of the week. *)
let tests handler uri =
  let put, get, delete, mem = methods handler uri in
  let weekdays =
    [|
      "Monday";
      "Tuesday";
      "Wednesday";
      "Thursday";
      "Friday";
      "Saturday";
      "Sunday";
    |]
  in
  (* Pipelining is facilitated by not binding (>>=) on responses, but joining them. *)
  Array.mapi (fun i d -> put (string_of_int i) d) weekdays
  |> Array.to_list
  |> Lwt.join
  >>= fun () ->
  List.init 7 (fun i -> mem (string_of_int i) >|= assert_bool "mem") |> Lwt.join
  >>= fun () ->
  mem "7" >>= fun b ->
  assert_bool "mem" (not b);
  List.init 7 (fun i -> get (string_of_int i) >|= assert_equal weekdays.(i))
  |> Lwt.join
  >>= fun () -> List.init 7 (fun i -> delete (string_of_int i)) |> Lwt.join

(* Now run those tests through the different low- and highlevel interfaces *)

module Connection = Cohttp_lwt_unix.Connection

(* Use the high-level Client interface *)
let test_client uri =
  (* high-level convenience functions. *)
  Client.put ~body:(`String "Spring") (Uri.with_path uri "season") >>= fun _ ->
  Client.get (Uri.with_path uri "season") >>= fun (_response, body) ->
  Body.to_string body >>= fun body ->
  assert_equal ~printer:Fun.id "Spring" body;

  (* simple request function accepting custom requests. *)
  let handler ?headers ?body ?absolute_form meth uri =
    ignore absolute_form;
    Client.call ?headers ?body meth uri
  in
  tests handler uri

(* The Client.{call, get, put, ...} functions by default use a new
 * connection for each request. In a high-latency environment or when
 * connection setup is expensive due to TLS one might want to use a persistent
 * connection. This can be done by using the lower-level Connection or
 * Connection_cache interface or by providing a different default connection
 * cache to the Client module. *)

(* Simple case: The server is known to support pipelining and won't close the
 * connection unexpectantly (timeout or number of requests may be limited). *)
let test_persistent uri =
  Connection.Net.resolve
    ~ctx:(Lazy.force Connection.Net.default_ctx)
    uri (* resolve hostname. *)
  >>= Connection.connect ~persistent:true
  >>= fun connection ->
  (* open connection *)
  let handler = Connection.call connection in
  tests handler uri >|= fun () -> Connection.close connection

(* An interim response, here 103 Early Hints, precedes the final response to
 * the same request. It used to be taken as the final response, and the
 * following responses were given to the wrong requests. *)
let test_interim_response () =
  let socket = Lwt_unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Lwt_unix.bind socket (Unix.ADDR_INET (Unix.inet_addr_loopback, 0))
  >>= fun () ->
  Lwt_unix.listen socket 1;
  let port =
    match Lwt_unix.getsockname socket with
    | Unix.ADDR_INET (_, port) -> port
    | Unix.ADDR_UNIX _ -> assert false
  in
  let uri = Uri.make ~scheme:"http" ~host:"127.0.0.1" ~port () in
  let server =
    Lwt_unix.accept socket >>= fun (fd, _) ->
    Lwt_unix.read fd (Bytes.create 4096) 0 4096 >>= fun _ ->
    let responses =
      "HTTP/1.1 103 Early Hints\r\nLink: </a.css>; rel=preload\r\n\r\n"
      ^ "HTTP/1.1 200 OK\r\nContent-Length: 5\r\n\r\nfirst"
      ^ "HTTP/1.1 200 OK\r\nContent-Length: 6\r\n\r\nsecond"
    in
    Lwt_unix.write_string fd responses 0 (String.length responses) >|= fun _ ->
    fd
  in
  Lwt.finalize
    (fun () ->
      Connection.Net.resolve ~ctx:(Lazy.force Connection.Net.default_ctx) uri
      >>= Connection.connect ~persistent:true
      >>= fun connection ->
      let get () =
        Connection.call connection `GET uri >>= fun (res, body) ->
        Body.to_string body >|= fun body -> (Response.status res, body)
      in
      let first = get () in
      let second = get () in
      first >>= fun first ->
      second >|= fun second ->
      Connection.close connection;
      assert_equal (`OK, "first") first;
      assert_equal (`OK, "second") second)
    (fun () ->
      (match Lwt.state server with
        | Lwt.Return fd -> Lwt_unix.close fd
        | Lwt.Fail _ | Lwt.Sleep ->
            Lwt.cancel server;
            Lwt.return_unit)
      >>= fun () -> Lwt_unix.close socket)

(* A call fails if the server sends interim responses without end. *)
let test_interim_limit () =
  let socket = Lwt_unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Lwt_unix.bind socket (Unix.ADDR_INET (Unix.inet_addr_loopback, 0))
  >>= fun () ->
  Lwt_unix.listen socket 1;
  let port =
    match Lwt_unix.getsockname socket with
    | Unix.ADDR_INET (_, port) -> port
    | Unix.ADDR_UNIX _ -> assert false
  in
  let server =
    Lwt_unix.accept socket >>= fun (fd, _) ->
    Lwt_unix.read fd (Bytes.create 4096) 0 4096 >>= fun _ ->
    let oc = Lwt_io.of_fd ~mode:Lwt_io.output fd in
    let rec loop () =
      Lwt_io.write oc "HTTP/1.1 103 Early Hints\r\n\r\n" >>= loop
    in
    Lwt.catch loop (fun _ -> Lwt_unix.close fd)
  in
  Lwt.finalize
    (fun () ->
      Lwt_unix.with_timeout 2. (fun () ->
          Lwt.try_bind
            (fun () ->
              Client.get (Uri.make ~scheme:"http" ~host:"127.0.0.1" ~port ()))
            (fun _ -> assert_failure "the call succeeded")
            (function
              | Failure reason ->
                  assert_equal ~printer:Fun.id
                    "Cohttp_lwt failed to read response: too many interim \
                     responses"
                    reason;
                  Lwt.return_unit
              | e -> Lwt.reraise e)))
    (fun () ->
      Lwt.cancel server;
      Lwt_unix.close socket)

(* In case persistent connections are not used, a new connection needs to be
 * opened for each request.
 * This might result in a massive amount of parallel connections. *)
let test_non_persistent uri =
  (* the resolved endpoint may be buffered to avoid stressing the resolver: *)
  Connection.Net.resolve ~ctx:(Lazy.force Connection.Net.default_ctx) uri
  >>= fun endp ->
  let handler ?headers ?body ?absolute_form meth uri =
    ignore absolute_form;
    Connection.connect ~persistent:false endp >>= fun connection ->
    Connection.call connection ?headers ?body meth uri
  in
  tests handler uri

(* Now the difficult case: We want to use persistent connections, but they may
 * not be supported or the server may close the connection unexpectedly.
 * In such a case the pending requests will fail with Connection.Retry. *)
let test_unknown uri =
  Connection.Net.resolve ~ctx:(Lazy.force Connection.Net.default_ctx) uri
  >>= fun endp ->
  (* buffer resolved endp *)
  Connection.connect ~persistent:false endp >>= fun c ->
  let connection = ref c in
  (* reference to open connection *)
  let rec handler ?headers ?body ?absolute_form meth uri =
    ignore absolute_form;
    Lwt.catch
      (fun () -> Connection.call !connection ?headers ?body meth uri)
      (function
        | Connection.Retry -> (
            (* We may safely retry. The request has not yet been processed by the
             * remote host. The connection has been gracefully shutdown. *)
            assert_bool "connection closed" (Connection.is_closed !connection);
            Connection.connect ~persistent:false endp >>= fun c ->
            connection := c;
            match body with
            (* Still, body may have been (partially) consumed and needs re-creation. *)
            | Some (`Stream _) -> raise Connection.Retry
            | None | Some (`Empty | `String _ | `Strings _) ->
                handler ?headers ?body meth uri)
        | e -> Lwt.reraise e)
  in
  tests handler uri

(* In that difficult case one might be better off using a Connection_cache which
 * will take care of those trivial retries and reconnecting: *)

module Cache = Cohttp_lwt_unix.Connection_cache

let test_cache uri =
  let cache = Cache.create () in
  let handler = Cache.call cache in
  (* <- this is a partial application *)
  tests handler uri

(* A server that reads each request and closes the connection without
 * answering may have processed it. The cache retries a GET, but not a POST,
 * which used to reach the server three times (#1159). *)
let test_cache_close_before_response () =
  let socket = Lwt_unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Lwt_unix.bind socket (Unix.ADDR_INET (Unix.inet_addr_loopback, 0))
  >>= fun () ->
  Lwt_unix.listen socket 8;
  let port =
    match Lwt_unix.getsockname socket with
    | Unix.ADDR_INET (_, port) -> port
    | Unix.ADDR_UNIX _ -> assert false
  in
  let uri = Uri.make ~scheme:"http" ~host:"127.0.0.1" ~port () in
  let received = ref 0 in
  let rec serve () =
    Lwt_unix.accept socket >>= fun (fd, _) ->
    Lwt_unix.read fd (Bytes.create 4096) 0 4096 >>= fun _ ->
    incr received;
    Lwt_unix.close fd >>= serve
  in
  let server = serve () in
  let call meth =
    received := 0;
    let handler = Cache.call (Cache.create ()) in
    Lwt.try_bind
      (fun () -> handler ~body:(`String "amount=10") meth uri)
      (fun (_, body) -> Body.drain_body body >|= fun () -> None)
      (fun e -> Lwt.return_some e)
    >|= fun e -> (e, !received)
  in
  Lwt.finalize
    (fun () ->
      call `GET >>= fun (e, received) ->
      assert_bool "GET fails with Retry" (e = Some Connection.Retry);
      assert_equal ~printer:string_of_int 3 received;
      call `POST >|= fun (e, received) ->
      assert_bool "POST fails, but not with Retry"
        (match e with Some Connection.Retry | None -> false | Some _ -> true);
      assert_equal ~printer:string_of_int 1 received)
    (fun () ->
      Lwt.cancel server;
      Lwt_unix.close socket)

(* When the connection of a tunnel is closed, the retry opens another tunnel.
 * It used to call the closed connection again (#1160). *)
let test_tunnel_retry () =
  let tunnels = ref 0 in
  let module Fake = struct
    module Net = Connection.Net

    exception Retry = Connection.Retry

    type t = { finalise : t -> unit Lwt.t; tunnel : int }

    let no_finalise _ = Lwt.return_unit

    let create ?(finalise = no_finalise) ?persistent:_ ?ctx:_ _ =
      { finalise; tunnel = 0 }

    let create_tunnel ?(finalise = no_finalise) ?ctx:_ _ _ =
      incr tunnels;
      { finalise; tunnel = !tunnels }

    let connect ?finalise ?persistent ?ctx endp =
      Lwt.return (create ?finalise ?persistent ?ctx endp)

    let shutdown _ = ()
    let close _ = ()
    let is_closed _ = false
    let length _ = 0
    let notify _ = fst (Lwt.wait ())

    (* The server has closed the first tunnel. *)
    let call t ?headers:_ ?body:_ ?absolute_form:_ _ _ =
      if t.tunnel = 1 then t.finalise t >>= fun () -> Lwt.fail Retry
      else Lwt.return (Response.make (), `Empty)
  end in
  let module Sleep = struct
    let sleep_ns _ = fst (Lwt.wait ())
  end in
  let module Cache = Cohttp_lwt.Connection_cache.Make_proxy (Fake) (Sleep) in
  let all_proxy = Uri.of_string "http://127.0.0.1:3128" in
  Cache.call
    (Cache.create ~all_proxy ())
    `GET
    (Uri.of_string "https://127.0.0.1/")
  >|= fun _ -> assert_equal ~printer:string_of_int 2 !tunnels

(* In case you want to stick with the convenience Client.{call, get, put, ...}
 * functions, you may set another default connection cache: *)

let test_client_cached uri =
  let cache = Cache.create () in
  Client.set_cache (Cache.call cache);
  test_client uri

module No_cache = Cohttp_lwt.Connection_cache.Make_no_cache (Connection)

(* A call that fails, here because its request body cannot be read, fails
 * through its promise only. It used to be raised again outside of any
 * promise, which stopped the program (#1153). *)
let test_no_cache_failure uri =
  let handler = No_cache.call (No_cache.create ()) in
  let body = `Stream (Lwt_stream.from (fun () -> Lwt.fail Exit)) in
  Lwt.try_bind
    (fun () -> handler ~body `PUT (Uri.with_path uri "failure"))
    (fun (_, body) ->
      Body.drain_body body >|= fun () -> assert_failure "the call succeeded")
    (function Exit -> Lwt.return_unit | e -> Lwt.reraise e)
  >>= fun () ->
  (* Let the other callbacks of the failed call run. *)
  Lwt.pause ()

(* [reset_server ()] is a socket bound to [port], by default one chosen by the
 * system, and the URI of that port. [serve_resets] accepts connections. *)
let reset_server ?(port = 0) () =
  let socket = Lwt_unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Lwt_unix.bind socket (Unix.ADDR_INET (Unix.inet_addr_loopback, port))
  >|= fun () ->
  let { Unix.ni_service; _ } =
    Unix.getnameinfo (Lwt_unix.getsockname socket) [ Unix.NI_NUMERICSERV ]
  in
  (socket, Uri.of_string ("http://127.0.0.1:" ^ ni_service ^ "/"))

(* [serve_resets socket f] runs [f] while [socket] accepts connections, and
 * resets each once it has read a request, before any response. *)
let serve_resets socket f =
  Lwt_unix.listen socket 8;
  let rec serve () =
    Lwt_unix.accept socket >>= fun (fd, _) ->
    Lwt_unix.read fd (Bytes.create 4096) 0 4096 >>= fun _ ->
    Lwt_unix.setsockopt_optint fd Unix.SO_LINGER (Some 0);
    Lwt_unix.close fd >>= serve
  in
  let server = serve () in
  Lwt.finalize f (fun () ->
      Lwt.cancel server;
      Lwt_unix.close socket)

(* [expect_failure call] checks that [call ()] fails, and not with [Retry],
 * instead of succeeding or never resolving. *)
let expect_failure call =
  Lwt.pick
    [
      Lwt.try_bind call
        (fun (_, body) ->
          Body.drain_body body >|= fun () -> Some "the call succeeded")
        (function
          | Connection.Retry -> Lwt.return_some "the call failed with Retry"
          | _ -> Lwt.return_none);
      (Lwt_unix.sleep 1. >|= fun () -> Some "the call is still pending");
    ]
  >|= Option.iter assert_failure

(* A call fails when its connection is reset before the response. It used to
 * never resolve. *)
let test_no_cache_reset () =
  let handler = No_cache.call (No_cache.create ()) in
  reset_server () >>= fun (socket, uri) ->
  serve_resets socket (fun () -> expect_failure (fun () -> handler `GET uri))

(* [serve_script handlers f] runs [f] with the URI of a server that serves its
 * first connection with the first handler, and so on. *)
let serve_script handlers f =
  reset_server () >>= fun (socket, uri) ->
  Lwt_unix.listen socket 8;
  let serve handler =
    Lwt_unix.accept socket >>= fun (fd, _) ->
    let read () =
      let buf = Bytes.create 4096 in
      Lwt_unix.read fd buf 0 4096 >|= Bytes.sub_string buf 0
    and write s = Lwt_unix.write_string fd s 0 (String.length s) >|= ignore in
    Lwt.finalize (fun () -> handler read write) (fun () -> Lwt_unix.close fd)
  in
  Lwt.finalize
    (fun () ->
      Lwt_unix.with_timeout 2. (fun () ->
          Lwt.both (f uri) (Lwt_list.iter_p serve handlers) >|= fst))
    (fun () -> Lwt_unix.close socket)

let answer read write =
  read () >>= fun _ -> write "HTTP/1.1 200 OK\r\nContent-Length: 2\r\n\r\nok"

let rec read_to_close read =
  read () >>= function "" -> Lwt.return_unit | _ -> read_to_close read

let check_body expected (_, body) =
  Body.to_string body >|= assert_equal ~printer:Fun.id expected

(* A call that waits for its response is cancelled, here by a timeout. *)
let cancelled call =
  Lwt.try_bind
    (fun () -> Lwt_unix.with_timeout 0.1 call)
    (fun _ -> assert_failure "the call succeeded")
    (function Lwt_unix.Timeout -> Lwt.return_unit | e -> Lwt.reraise e)

(* A cancelled call closes its connection, and the next call opens another. The
 * connection used to stay open, and a cache to use it again (#1155). *)
let test_cancel handler () =
  serve_script
    [ (fun read _ -> read_to_close read); answer ]
    (fun uri ->
      cancelled (fun () -> handler `GET uri) >>= fun () ->
      handler `GET uri >>= check_body "ok")

(* A call that waits behind another one is cancelled. The first one gets all of
 * its response, and the next call does not wait for it. *)
let test_cache_cancel_behind () =
  let handler = Cache.call (Cache.create ~parallel:1 ()) in
  let resume, resume_r = Lwt.wait () in
  serve_script
    [
      (fun read write ->
        read () >>= fun _ ->
        write "HTTP/1.1 200 OK\r\nContent-Length: 6\r\n\r\nabc" >>= fun () ->
        resume >>= fun () ->
        write "def" >>= fun () -> read_to_close read);
      answer;
    ]
    (fun uri ->
      handler `GET uri >>= fun first ->
      cancelled (fun () -> handler `GET uri) >>= fun () ->
      handler `GET uri >>= check_body "ok" >>= fun () ->
      Lwt.wakeup_later resume_r ();
      check_body "abcdef" first)

(* A call is cancelled while it waits for a connection of a full cache. It used
 * to be sent once a connection was free. *)
let test_cache_cancel_full () =
  let handler = Cache.call (Cache.create ~parallel:1 ~depth:1 ()) in
  let started, started_r = Lwt.wait () and resume, resume_r = Lwt.wait () in
  let target = ref "" in
  serve_script
    [
      (fun read write ->
        read () >>= fun _ ->
        Lwt.wakeup_later started_r ();
        answer (fun () -> resume) write >>= fun () ->
        answer
          (fun () ->
            read () >|= fun s ->
            target := List.nth (String.split_on_char ' ' s) 1)
          write);
    ]
    (fun uri ->
      let get path = handler `GET (Uri.with_path uri path) in
      let first = get "/first" in
      started >>= fun () ->
      cancelled (fun () -> get "/cancelled") >>= fun () ->
      Lwt.wakeup_later resume_r ();
      first >>= check_body "ok" >>= fun () ->
      get "/next" >>= check_body "ok" >|= fun () ->
      assert_equal ~printer:Fun.id "/next" !target)

(* A call is cancelled before it is sent, while the request before it is
 * written. That request does not fail, and the connection is used again. *)
let test_cache_cancel_unsent () =
  let handler = Cache.call (Cache.create ~parallel:1 ()) in
  let stream, push = Lwt_stream.create () in
  let started, started_r = Lwt.wait () in
  let rec read_body read received =
    if Filename.check_suffix received "abc\r\n0\r\n\r\n" then
      Lwt.return received
    else
      read () >>= function
      | "" -> Lwt.fail End_of_file
      | s -> read_body read (received ^ s)
  in
  serve_script
    [
      (fun read write ->
        read () >>= fun s ->
        Lwt.wakeup_later started_r ();
        answer (fun () -> read_body read s) write >>= fun () ->
        answer read write);
    ]
    (fun uri ->
      let first = handler ~body:(`Stream stream) `POST uri in
      started >>= fun () ->
      cancelled (fun () -> handler `GET uri) >>= fun () ->
      push (Some "abc");
      push None;
      first >>= check_body "ok" >>= fun () ->
      handler `GET uri >>= check_body "ok")

(* Connects slowly, so that what the server sends first is there to be read
 * before a request is written. *)
module Slow_net = struct
  include Connection.Net

  let connect_endp ~ctx endp =
    connect_endp ~ctx endp >>= fun res ->
    Lwt_unix.sleep 0.05 >|= fun () -> res
end

module Slow_cache =
  Cohttp_lwt.Connection_cache.Make
    (Cohttp_lwt.Connection.Make
       (Slow_net))
       (struct
         let sleep_ns ns = Lwt_unix.sleep (Int64.to_float ns /. 1e9)
       end)

(* A server sends a response before it gets a request, and the call goes to
 * another connection. It used to fail with [Queue.Empty]. *)
let test_cache_unsolicited_response () =
  serve_script
    [
      (fun read write ->
        write "HTTP/1.1 408 Request Timeout\r\nContent-Length: 0\r\n\r\n"
        >>= fun () -> read_to_close read);
      answer;
    ]
    (fun uri ->
      Slow_cache.call (Slow_cache.create ()) `GET uri >>= check_body "ok")

(* With a cache, a call fails when no server listens. The cache then forgets
 * the failed connection: the next call reaches the server, and fails when it
 * resets the connection. Both calls used to never resolve. *)
let test_cache_connection_failure () =
  let handler = Cache.call (Cache.create ()) in
  reset_server () >>= fun (socket, uri) ->
  (* macOS ignores a connection to a bound port that does not listen, instead
   * of refusing it. *)
  Lwt_unix.close socket >>= fun () ->
  expect_failure (fun () -> handler `GET uri) >>= fun () ->
  reset_server ?port:(Uri.port uri) () >>= fun (socket, _) ->
  serve_resets socket (fun () -> expect_failure (fun () -> handler `GET uri))

(* With a cache, a call whose request body cannot be read fails, then the
 * server resets its connection, where the failed call remains. The next call
 * fails too. *)
let test_cache_failure_then_reset () =
  let handler = Cache.call (Cache.create ()) in
  let body = `Stream (Lwt_stream.from (fun () -> Lwt.fail Exit)) in
  reset_server () >>= fun (socket, uri) ->
  serve_resets socket (fun () ->
      Lwt.try_bind
        (fun () -> handler ~body `PUT uri)
        (fun (_, body) ->
          Body.drain_body body >|= fun () -> assert_failure "the call succeeded")
        (function Exit -> Lwt.return_unit | e -> Lwt.reraise e)
      >>= fun () ->
      (* The headers of the failed call reach the server, which serves one
       * connection at a time: it resets the connection of this call after
       * that of the failed one. *)
      expect_failure (fun () -> handler `GET uri))

(* On a connection of unknown persistence, a streamed request body is read
 * before the request is written. A call whose body cannot be read fails, and
 * its connection is finalised once. The call used to never resolve. *)
let test_unknown_persistence_body_failure uri =
  let finalised = ref 0 in
  let finalise _ =
    incr finalised;
    Lwt.return_unit
  in
  Connection.Net.resolve ~ctx:(Lazy.force Connection.Net.default_ctx) uri
  >>= Connection.connect ~finalise
  >>= fun connection ->
  let body = `Stream (Lwt_stream.from (fun () -> Lwt.fail Exit)) in
  expect_failure (fun () ->
      Connection.call connection ~body `PUT (Uri.with_path uri "failure"))
  >>= fun () ->
  (* Let the reader see the end of the closed connection. *)
  Lwt_unix.sleep 0.1 >|= fun () ->
  assert_equal ~printer:string_of_int 1 !finalised

let test_expect_continue uri =
  let port = Option.get (Uri.port uri) in
  let addr = Unix.ADDR_INET (Unix.inet_addr_loopback, port) in
  Lwt_unix.with_timeout 5. (fun () ->
      Lwt_io.with_connection addr (fun (ic, oc) ->
          Lwt_io.write oc
            "PUT /continue HTTP/1.1\r\n\
             Host: localhost\r\n\
             Expect: 100-Continue\r\n\
             Content-Length: 3\r\n\
             Connection: close\r\n\
             \r\n"
          >>= fun () ->
          Lwt_io.flush oc >>= fun () ->
          Lwt_io.read_line ic >>= fun status ->
          assert_equal ~printer:Fun.id "HTTP/1.1 100 Continue" status;
          Lwt_io.read_line ic >>= fun line ->
          assert_equal "" line;
          Lwt_io.write oc "abc" >>= fun () ->
          Lwt_io.flush oc >>= fun () ->
          Lwt_io.read_line ic >|= fun status ->
          assert_equal ~printer:Fun.id "HTTP/1.1 204 No Content" status))

(* The connection is closed when a response body cannot be read to its end, and
 * the calls that wait for it fail. The connection used to stay open, and the
 * calls used to never resolve. *)
let test_body_failure () =
  let serve socket response =
    Lwt_unix.accept socket >>= fun (fd, _) ->
    let buf = Bytes.create 4096 in
    Lwt_unix.read fd buf 0 4096 >>= fun _ ->
    Lwt_unix.write_string fd response 0 (String.length response) >>= fun _ ->
    Lwt_unix.shutdown fd Unix.SHUTDOWN_SEND;
    let rec to_close () =
      Lwt_unix.read fd buf 0 4096 >>= function
      | 0 -> Lwt_unix.close fd
      | _ -> to_close ()
    in
    to_close ()
  in
  let check socket endp framing =
    let server = serve socket ("HTTP/1.1 200 OK\r\n" ^ framing) in
    Connection.connect ~persistent:true endp >>= fun connection ->
    let first = Connection.call connection `GET Uri.empty in
    let second = Connection.call connection `GET Uri.empty in
    let fails call =
      Lwt.try_bind call
        (fun () -> assert_failure "the call succeeded")
        (function Failure _ -> Lwt.return_unit | e -> Lwt.reraise e)
    in
    fails (fun () -> first >>= fun (_, body) -> Body.drain_body body)
    >>= fun () ->
    fails (fun () -> second >|= ignore) >>= fun () ->
    server >|= fun () ->
    assert_bool "connection closed" (Connection.is_closed connection)
  in
  reset_server () >>= fun (socket, uri) ->
  Lwt_unix.listen socket 8;
  Connection.Net.resolve ~ctx:(Lazy.force Connection.Net.default_ctx) uri
  >>= fun endp ->
  Lwt.finalize
    (fun () ->
      Lwt_unix.with_timeout 5. (fun () ->
          Lwt_list.iter_s (check socket endp)
            [
              "Content-Length: 9\r\n\r\nabc";
              "Transfer-Encoding: chunked\r\n\r\n3\r\nabc\r\n";
              "Transfer-Encoding: chunked\r\n\r\nzz\r\n";
            ]))
    (fun () -> Lwt_unix.close socket)

let tests uri =
  [
    ("expect continue", fun () -> test_expect_continue uri);
    ("body failure", test_body_failure);
    ("failure without cache", fun () -> test_no_cache_failure uri);
    ("reset without cache", test_no_cache_reset);
    ("cancel without cache", test_cancel (No_cache.call (No_cache.create ())));
    ("cancel with cache", test_cancel (Cache.call (Cache.create ())));
    ("cancel behind another call", test_cache_cancel_behind);
    ("cancel with a full cache", test_cache_cancel_full);
    ("cancel an unsent call", test_cache_cancel_unsent);
    ("unsolicited response with cache", test_cache_unsolicited_response);
    ("connection failure with cache", test_cache_connection_failure);
    ("failure then reset with cache", test_cache_failure_then_reset);
    ( "body failure with unknown persistence",
      fun () -> test_unknown_persistence_body_failure uri );
    ("high-level interface", fun () -> test_persistent uri);
    ("persistent connection", fun () -> test_persistent uri);
    ("interim response", test_interim_response);
    ("interim response limit", test_interim_limit);
    ("non-persistent connection", fun () -> test_non_persistent uri);
    ("unknown persistence connection", fun () -> test_unknown uri);
    ("cache", fun () -> test_cache uri);
    ("retry with another tunnel", test_tunnel_retry);
    ("high-level cached interface", fun () -> test_client_cached uri);
    ("close before response with cache", test_cache_close_before_response);
  ]

let _ =
  test_server tests |> Cohttp_lwt_unix_test.run_async_tests |> Lwt_main.run
