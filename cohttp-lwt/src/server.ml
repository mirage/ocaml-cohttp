open Lwt.Infix
module Header = Cohttp.Header
module Connection = Cohttp.Connection

module Make (IO : S.IO) = struct
  module IO = IO
  module Request = Make.Request (IO)
  module Response = Make.Response (IO)

  type response = Http.Response.t * Body.t
  type body = Body.t

  let src = Logs.Src.create "cohttp.lwt.server" ~doc:"Cohttp Lwt server module"

  module Log = (val Logs.src_log src : Logs.LOG)

  type conn = IO.conn * Connection.t

  type response_action =
    [ `Expert of Http.Response.t * (IO.ic -> IO.oc -> unit Lwt.t)
    | `Response of Http.Response.t * Body.t ]

  type t = {
    callback : conn -> Http.Request.t -> Body.t -> response_action Lwt.t;
    conn_closed : conn -> unit;
  }

  let make_response_action ?(conn_closed = ignore) ~callback () =
    { conn_closed; callback }

  let make ?conn_closed ~callback () =
    let callback conn req body =
      callback conn req body >|= fun rsp -> `Response rsp
    in
    make_response_action ?conn_closed ~callback ()

  let make_expert ?conn_closed ~callback () =
    let callback conn req body =
      callback conn req body >|= fun rsp -> `Expert rsp
    in
    make_response_action ?conn_closed ~callback ()

  module Transfer_IO = Cohttp.Private.Transfer_io.Make (IO)

  let resolve_local_file ~docroot ~uri =
    Cohttp.Path.resolve_local_file ~docroot ~uri

  let respond ?headers ~status ~body () =
    let encoding =
      match headers with
      | None -> Body.transfer_encoding body
      | Some headers -> (
          match Header.get_transfer_encoding headers with
          | Http.Transfer.Unknown -> Body.transfer_encoding body
          | t -> t)
    in
    let res = Response.make ~status ~encoding ?headers () in
    Lwt.return (res, body)

  let respond_string ?headers ~status ~body () =
    let res =
      Response.make ~status
        ~encoding:(Http.Transfer.Fixed (Int64.of_int (String.length body)))
        ?headers ()
    in
    let body = Body.of_string body in
    Lwt.return (res, body)

  let respond_error ?headers ?(status = `Internal_server_error) ~body () =
    respond_string ?headers ~status ~body:("Error: " ^ body) ()

  let respond_redirect ?headers ~uri () =
    let headers =
      match headers with
      | None -> Header.init_with "location" (Uri.to_string uri)
      | Some h -> Header.add_unless_exists h "location" (Uri.to_string uri)
    in
    respond ~headers ~status:`Found ~body:`Empty ()

  let respond_need_auth ?headers ~auth () =
    let headers = match headers with None -> Header.init () | Some h -> h in
    let headers = Header.add_authorization_req headers auth in
    respond ~headers ~status:`Unauthorized ~body:`Empty ()

  let respond_not_found ?uri () =
    let body =
      match uri with
      | None -> "Not found"
      | Some uri -> "Not found: " ^ Uri.to_string uri
    in
    respond_string ~status:`Not_found ~body ()

  let read_body ic req =
    match Http.Request.has_body req with
    | `Yes ->
        let reader = Request.make_body_reader req ic in
        let body_stream = Body.create_stream Request.read_body_chunk reader in
        Body.of_stream body_stream
    | `No | `Unknown -> `Empty

  (* Skips what the handler has not read of a request body. [false] means that
     too much is left, so the connection cannot be used again. *)
  let skip_body body =
    let rec skip left stream =
      if left < 0 then Lwt.return_false
      else
        Lwt_stream.get stream >>= function
        | None -> Lwt.return_true
        | Some chunk -> skip (left - String.length chunk) stream
    in
    match body with
    | `Stream s -> skip Cohttp.Request.Private.max_unread_body s
    | #Cohttp.Body.t -> Lwt.return_true

  let handle_request callback conn req body =
    Log.debug (fun m -> m "Handle request: %a." Request.pp_hum req);
    Lwt.catch
      (fun () -> callback conn req body)
      (function
        | Out_of_memory -> Lwt.reraise Out_of_memory
        | exn ->
            Log.err (fun f ->
                f "Error handling %a: %s" Request.pp_hum req
                  (Printexc.to_string exn));
            respond_error ~body:"Internal Server Error" () >|= fun rsp ->
            `Response rsp)

  (* Reads what remains of a response body when the client left: some streams
     release a resource at their end, such as the file of
     [Cohttp_lwt_unix.Server.respond_file]. *)
  let drop_unsent_body : Body.t -> unit Lwt.t = function
    | #Cohttp.Body.t -> Lwt.return_unit
    | `Stream stream ->
        (* A stream that is always ready must not block the other promises. *)
        Lwt_stream.iter_s (fun _ -> Lwt.pause ()) stream

  let handle_response ~keep_alive oc res body conn_closed handle_client =
    IO.catch (fun () ->
        Response.write ~flush:false
          (fun writer -> Body.write_body (Response.write_body writer) body)
          res oc)
    >>= function
    | Ok () ->
        if keep_alive then handle_client oc
        else
          let () = conn_closed () in
          Lwt.return_unit
    | Error e ->
        Log.info (fun m -> m "IO error while writing body: %a" IO.pp_error e);
        conn_closed ();
        drop_unsent_body body

  let rec handle_client ic oc conn spec =
    Request.read ic >>= function
    | `Eof ->
        spec.conn_closed conn;
        Lwt.return_unit
    | `Invalid data ->
        Log.err (fun m -> m "invalid input %s while handling client" data);
        spec.conn_closed conn;
        Lwt.return_unit
    | `Ok req -> (
        (if Cohttp.Request.Private.expects_continue req then
           Response.write_header (Http.Response.make ~status:`Continue ()) oc
           >>= fun () -> IO.flush oc
         else Lwt.return_unit)
        >>= fun () ->
        let body = read_body ic req in
        handle_request spec.callback conn req body >>= fun response ->
        skip_body body >>= fun skipped ->
        match response with
        | `Response (res, body) ->
            let keep_alive =
              skipped
              && Http.Request.is_keep_alive req
              && Http.Response.is_keep_alive res
            in
            let res =
              let headers =
                Http.Header.add_unless_exists
                  (Http.Response.headers res)
                  "connection"
                  (if keep_alive then "keep-alive" else "close")
              in
              { res with Http.Response.headers }
            in
            handle_response ~keep_alive oc res body
              (fun () -> spec.conn_closed conn)
              (fun oc -> handle_client ic oc conn spec)
        | `Expert (res, io_handler) ->
            Response.write_header res oc >>= fun () ->
            io_handler ic oc >>= fun () ->
            if skipped then handle_client ic oc conn spec
            else (
              spec.conn_closed conn;
              Lwt.return_unit))

  let callback spec io_id ic oc =
    let conn_id = Connection.create () in
    let conn_closed () = spec.conn_closed (io_id, conn_id) in
    Lwt.catch
      (fun () ->
        IO.catch (fun () -> handle_client ic oc (io_id, conn_id) spec)
        >>= function
        | Ok () -> Lwt.return_unit
        | Error e ->
            Log.info (fun m ->
                m "IO error while handling client: %a" IO.pp_error e);
            conn_closed ();
            Lwt.return_unit)
      (fun e ->
        conn_closed ();
        Lwt.reraise e)
end
