module Server = Cohttp_async.Server
module Body = Cohttp_async.Body
module Deferred = Async_kernel.Deferred
open Async_kernel

let ( let+ ) x f = Deferred.map x ~f
let ( let* ) x f = Deferred.bind x ~f

let server req body =
  if Http.Request.resource req = "/short" then
    let headers =
      Http.Header.of_list [ ("content-length", "10"); ("connection", "close") ]
    in
    let rsp = Http.Response.make ~headers () in
    Cohttp_async_test.expert ~rsp
      (fun _ oc ->
        Async_unix.Writer.write oc "short";
        Async_unix.Writer.close oc)
      req body
  else if Http.Request.resource req = "/cut-headers" then
    (* [expert] writes the interim response. *)
    let rsp = Http.Response.make ~status:`Continue () in
    Cohttp_async_test.expert ~rsp
      (fun _ oc ->
        Async_unix.Writer.write oc "HTTP/1.1 200 OK\r\nX-Cut: a";
        Async_unix.Writer.close oc)
      req body
  else if Http.Request.resource req = "/echo" then
    let reply =
      let* body = Body.to_string body in
      Server.respond_string body
    in
    Cohttp_async_test.const reply req Body.empty
  else
    let reply =
      let body = Body.of_string "hello curl" in
      Server.respond `OK ~body
    in
    Cohttp_async_test.const reply req body

let body_error uri output () =
  let module C = Cohttp_curl_async in
  let req =
    C.Request.create `GET ~uri:(Uri.to_string uri) ~input:C.Source.empty ~output
  in
  let resp = C.submit (C.Context.create ()) req in
  let* headers = C.Response.response resp in
  let+ body = C.Response.body resp in
  Curl.cleanup (C.Response.Expert.curl resp);
  assert (Result.is_ok headers);
  assert (Result.is_error body)

let cut_headers uri () =
  let module C = Cohttp_curl_async in
  let req =
    C.Request.create `GET
      ~uri:(Uri.to_string (Uri.with_path uri "/cut-headers"))
      ~input:C.Source.empty ~output:C.Sink.string
  in
  let resp = C.submit (C.Context.create ()) req in
  let* body = C.Response.body resp in
  assert (Result.is_error body);
  let+ headers =
    Async_unix.Clock.with_timeout
      (Core.Time_float.Span.of_sec 3.)
      (C.Response.response resp)
  in
  Curl.cleanup (C.Response.Expert.curl resp);
  match headers with
  | `Result headers -> assert (Result.is_error headers)
  | `Timeout -> failwith "no response"

(* curl waits for 100 Continue before it sends a large body. *)
let request_body uri () =
  let module C = Cohttp_curl_async in
  let ctx = C.Context.create () in
  let uri = Uri.to_string (Uri.with_path uri "/echo") in
  Deferred.List.iter ~how:`Sequential
    [ "hello"; String.make 3_000_000 'a' ]
    ~f:(fun sent ->
      let req =
        C.Request.create `POST ~uri ~input:(C.Source.string sent)
          ~output:C.Sink.string
      in
      let resp = C.submit ctx req in
      let+ received = C.Response.body resp in
      Curl.cleanup (C.Response.Expert.curl resp);
      match received with
      | Ok received -> assert (received = sent)
      | Error e -> failwith (C.Error.message e))

let test =
  Cohttp_async_test.test_server_s ~port:25_290 server (fun uri ->
      [
        ( "simple request",
          fun () ->
            let uri = Uri.to_string uri in
            let input = Cohttp_curl_async.Source.empty in
            let output =
              Cohttp_curl_async.Sink.string_with_limit ~max_bytes:10
            in
            let ctx = Cohttp_curl_async.Context.create () in
            let req =
              Cohttp_curl_async.Request.create `GET ~uri ~input ~output
            in
            let resp = Cohttp_curl_async.submit ctx req in
            let+ body =
              Cohttp_curl_async.Response.body resp >>| function
              | Ok s -> s
              | Error _ -> assert false
            in
            Curl.cleanup (Cohttp_curl_async.Response.Expert.curl resp);
            Alcotest.check Alcotest.string "test 1" body "hello curl" );
        ( "body limit after headers",
          body_error uri (Cohttp_curl_async.Sink.string_with_limit ~max_bytes:9)
        );
        ( "truncated body after headers",
          body_error (Uri.with_path uri "/short") Cohttp_curl_async.Sink.string
        );
        ("headers cut short", cut_headers uri);
        ("request body", request_body uri);
      ])

let _ =
  let run =
    let* _ = Cohttp_async_test.run_async_tests test in
    Async_unix.Shutdown.exit 0
  in
  Deferred.don't_wait_for run;
  Core.never_returns (Async_unix.Scheduler.go ())
