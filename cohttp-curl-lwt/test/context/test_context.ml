open Lwt.Syntax
module C = Cohttp_curl_lwt

let server req body =
  Cohttp_lwt_unix_test.const
    (Cohttp_lwt_unix.Server.respond_string ~status:`OK ~body:"ok" ())
    req body

let test =
  Cohttp_lwt_unix_test.test_server_s ~port:25191 server (fun uri ->
      let ctx = C.Context.create () in
      let start () =
        C.submit ctx
          (C.Request.create `GET ~uri:(Uri.to_string uri) ~input:C.Source.empty
             ~output:C.Sink.string)
      in
      let check_cancel cancel =
        let other = start () in
        let response = start () in
        let head = C.Response.response response
        and body = C.Response.body response in
        cancel response;
        assert (Lwt.state head = Lwt.Fail Lwt.Canceled);
        assert (Lwt.state body = Lwt.Fail Lwt.Canceled);
        Curl.cleanup (C.Response.Expert.curl response);
        let+ result = C.Response.body other in
        Curl.cleanup (C.Response.Expert.curl other);
        assert (result = Ok "ok")
      in
      [
        ( "cancel response",
          fun () -> check_cancel (fun r -> Lwt.cancel (C.Response.response r))
        );
        ( "cancel body",
          fun () -> check_cancel (fun r -> Lwt.cancel (C.Response.body r)) );
      ])

let _ = test |> Cohttp_lwt_unix_test.run_async_tests |> Lwt_main.run
