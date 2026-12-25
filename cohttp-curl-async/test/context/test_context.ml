open Async_kernel
module C = Cohttp_curl_async

let ( let* ) x f = Deferred.bind x ~f

let server req body =
  let* () =
    if Http.Request.resource req = "/slow" then
      Async_unix.Clock.after (Core.Time_float.Span.of_ms 50.)
    else Deferred.unit
  in
  Cohttp_async_test.const (Cohttp_async.Server.respond `OK) req body

let test =
  Cohttp_async_test.test_server_s ~port:25291 server (fun uri ->
      let ctx = C.Context.create () in
      let call path ms =
        let uri = Uri.with_path uri path |> Uri.to_string in
        let req =
          C.Request.create `GET ~uri ~input:C.Source.empty
            ~output:C.Sink.discard
            ~timeout:(Core.Time_float.Span.of_ms ms)
        in
        let curl = C.Request.Expert.curl req in
        Curl.set_forbidreuse curl true;
        let* result = C.Response.body (C.submit ctx req) in
        Curl.cleanup curl;
        return result
      in
      [
        ( "cancel before headers",
          fun () ->
            let req =
              C.Request.create `GET ~uri:(Uri.to_string uri)
                ~input:C.Source.empty ~output:C.Sink.discard
            in
            let response = C.submit ctx req in
            C.Response.cancel response;
            C.Response.cancel response;
            let* head, body =
              Deferred.both
                (C.Response.response response)
                (C.Response.body response)
            in
            Curl.cleanup (C.Request.Expert.curl req);
            assert (Result.is_error head && Result.is_error body);
            Deferred.unit );
        ( "socket reuse",
          fun () ->
            Deferred.List.iter ~how:`Sequential (List.init 12 Fun.id)
              ~f:(fun _ ->
                let* result = call "/" 1000. in
                assert (Result.is_ok result);
                Deferred.unit) );
        ( "positive sub-millisecond timeout",
          fun () ->
            let* result = call "/slow" 0.25 in
            match result with
            | Error e when C.Error.is_timeout e -> Deferred.unit
            | _ -> failwith "expected timeout" );
      ])

let () =
  don't_wait_for
    (let* _ = Cohttp_async_test.run_async_tests test in
     Async_unix.Shutdown.exit 0);
  Core.never_returns (Async_unix.Scheduler.go ())
