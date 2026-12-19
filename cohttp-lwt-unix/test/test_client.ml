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

(* In case you want to stick with the convenience Client.{call, get, put, ...}
 * functions, you may set another default connection cache: *)

let test_client_cached uri =
  let cache = Cache.create () in
  Client.set_cache (Cache.call cache);
  test_client uri

(* A call that fails, here because its request body cannot be read, fails
 * through its promise only. It used to be raised again outside of any
 * promise, which stopped the program (#1153). *)
let test_no_cache_failure uri =
  let module No_cache = Cohttp_lwt.Connection_cache.Make_no_cache (Connection)
  in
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

let tests uri =
  [
    ("failure without cache", fun () -> test_no_cache_failure uri);
    ("high-level interface", fun () -> test_persistent uri);
    ("persistent connection", fun () -> test_persistent uri);
    ("non-persistent connection", fun () -> test_non_persistent uri);
    ("unknown persistence connection", fun () -> test_unknown uri);
    ("cache", fun () -> test_cache uri);
    ("high-level cached interface", fun () -> test_client_cached uri);
    ("close before response with cache", test_cache_close_before_response);
  ]

let _ =
  test_server tests |> Cohttp_lwt_unix_test.run_async_tests |> Lwt_main.run
