module Server = Cohttp_lwt_unix.Server
module Body = Cohttp_lwt.Body
open Lwt.Syntax
open Lwt.Infix

let server req body =
  if Http.Request.resource req = "/short" then
    let headers =
      Http.Header.of_list [ ("content-length", "10"); ("connection", "close") ]
    in
    let rsp = Http.Response.make ~headers () in
    Cohttp_lwt_unix_test.expert ~rsp
      (fun _ oc ->
        let* () = Lwt_io.write oc "short" in
        Lwt_io.close oc)
      req body
  else if Http.Request.resource req = "/cut-headers" then
    (* [expert] writes the interim response. *)
    let rsp = Http.Response.make ~status:`Continue () in
    Cohttp_lwt_unix_test.expert ~rsp
      (fun _ oc ->
        let* () = Lwt_io.write oc "HTTP/1.1 200 OK\r\nX-Cut: a" in
        Lwt_io.close oc)
      req body
  else if Http.Request.resource req = "/echo" then
    let reply =
      let* body = Body.to_string body in
      Server.respond_string ~status:`OK ~body ()
    in
    Cohttp_lwt_unix_test.const reply req Body.empty
  else
    let reply =
      let body = Body.of_string "hello curl" in
      Server.respond ~status:`OK ~body ()
    in
    Cohttp_lwt_unix_test.const reply req body

let body_error uri output () =
  let module C = Cohttp_curl_lwt in
  let req =
    C.Request.create `GET ~uri:(Uri.to_string uri) ~input:C.Source.empty ~output
  in
  let resp = C.submit (C.Context.create ()) req in
  let* headers = C.Response.response resp in
  let+ body = C.Response.body resp in
  Curl.cleanup (C.Response.Expert.curl resp);
  assert (Result.is_ok headers);
  assert (Result.is_error body)

let check_error = function Ok _ -> failwith "expected error" | Error _ -> ()

let cut_headers uri () =
  let module C = Cohttp_curl_lwt in
  let req =
    C.Request.create `GET
      ~uri:(Uri.to_string (Uri.with_path uri "/cut-headers"))
      ~input:C.Source.empty ~output:C.Sink.string
  in
  let resp = C.submit (C.Context.create ()) req in
  let* body = C.Response.body resp in
  check_error body;
  let+ headers =
    Lwt_unix.with_timeout 3. (fun () -> C.Response.response resp)
  in
  Curl.cleanup (C.Response.Expert.curl resp);
  check_error headers

let without_error = function
  | Ok s -> s
  | Error e -> failwith (Cohttp_curl_lwt.Error.message e)

(* curl waits for 100 Continue before it sends a large body. *)
let request_body uri () =
  let module C = Cohttp_curl_lwt in
  let ctx = C.Context.create () in
  let uri = Uri.to_string (Uri.with_path uri "/echo") in
  Lwt_list.iter_s
    (fun sent ->
      let req =
        C.Request.create `POST ~uri ~input:(C.Source.string sent)
          ~output:C.Sink.string
      in
      let resp = C.submit ctx req in
      let+ received = C.Response.body resp >|= without_error in
      Curl.cleanup (C.Response.Expert.curl resp);
      assert (received = sent))
    [ "hello"; String.make 3_000_000 'a' ]

let test =
  Cohttp_lwt_unix_test.test_server_s ~port:25_190 server (fun uri ->
      [
        ( "simple request",
          fun () ->
            let uri = Uri.to_string uri in
            let input = Cohttp_curl_lwt.Source.empty in
            let output = Cohttp_curl_lwt.Sink.string_with_limit ~max_bytes:10 in
            let ctx = Cohttp_curl_lwt.Context.create () in
            let req = Cohttp_curl_lwt.Request.create `GET ~uri ~input ~output in
            let resp = Cohttp_curl_lwt.submit ctx req in
            let+ body = Cohttp_curl_lwt.Response.body resp >|= without_error in
            Curl.cleanup (Cohttp_curl_lwt.Response.Expert.curl resp);
            Alcotest.check Alcotest.string "test 1" body "hello curl" );
        ( "failing request",
          fun () ->
            let uri = "0.0.0.0:45_120" in
            let input = Cohttp_curl_lwt.Source.empty in
            let output = Cohttp_curl_lwt.Sink.string in
            let ctx = Cohttp_curl_lwt.Context.create () in
            let req = Cohttp_curl_lwt.Request.create `GET ~uri ~input ~output in
            let resp = Cohttp_curl_lwt.submit ctx req in
            let* http_resp = Cohttp_curl_lwt.Response.response resp in
            check_error http_resp;
            let+ body = Cohttp_curl_lwt.Response.body resp in
            Curl.cleanup (Cohttp_curl_lwt.Response.Expert.curl resp);
            check_error body );
        ( "body limit after headers",
          body_error uri (Cohttp_curl_lwt.Sink.string_with_limit ~max_bytes:9)
        );
        ( "truncated body after headers",
          body_error (Uri.with_path uri "/short") Cohttp_curl_lwt.Sink.string );
        ("headers cut short", cut_headers uri);
        ("request body", request_body uri);
      ])

let _ = test |> Cohttp_lwt_unix_test.run_async_tests |> Lwt_main.run
