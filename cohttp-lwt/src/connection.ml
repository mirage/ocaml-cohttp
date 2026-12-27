exception Retry
(** Raised on failed requests that may be safely retried - even on
    non-idempotent requests. Raised for example on timeout or connection
    suhtdown by remote end. *)

module Make (Net : S.Net) : S.Connection with module Net = Net = struct
  module Net = Net
  module IO = Net.IO
  module Response = Make.Response (IO)
  module Request = Make.Request (IO)
  module Header = Cohttp.Header
  open IO

  let src = Logs.Src.create "cohttp.lwt.client" ~doc:"Cohttp Lwt client"

  module Log = (val Logs.src_log src : Logs.LOG)

  exception Retry = Retry

  type state =
    | Connecting of (IO.ic * IO.oc) Lwt.t
    (* Waiting for the TCP handshake / TLS connection setup *)
    | Full of (IO.ic * IO.oc)
    (* "full-duplex". May send requests, may be waiting for responses / EOF. *)
    | Closing of (IO.ic * IO.oc)
    (* still in "full-duplex", but no new requests may be queued.
     * Will shutdown oc as soon as the last request went out. *)
    | Half of IO.ic
    (* oc has been closed, waiting for outstanding responses on ic. *)
    | Closed
    | Failed of exn
  [@@warning "-37"]
  (* enable warning when https://github.com/mirage/ocaml-conduit/pull/319 is released *)

  type req_resr = {
    absolute_form : bool;
    uri : Uri.t;
    meth : Cohttp.Code.meth;
    headers : Header.t;
    body : Body.t;
    res : (Response.t * Body.t) Lwt.t;
    res_r : (Response.t * Body.t) Lwt.u;
  }

  type persistent = [ `True | `False | `Unknown ]

  type t = {
    mutable state : state;
    mutable persistent : persistent;
        (* keep alive + Chunked supported ? -> essentially HTTP 1.1 *)
    in_flight : req_resr Queue.t (* requests being written or written *);
    waiting : req_resr Queue.t (* requests the writer has not taken yet *);
    condition : unit Lwt_condition.t (* watching queues *);
    finalise : t -> unit Lwt.t;
    mutable finalised : bool;
  }

  let length connection =
    Queue.length connection.in_flight + Queue.length connection.waiting

  let notify connection = Lwt_condition.wait connection.condition

  let queue_fail connection queue e =
    let q =
      match queue with
      | `In_flight -> connection.in_flight
      | `Waiting -> connection.waiting
    in
    (* The remote end may have processed requests already in flight. Only
       idempotent methods can be retried in that case (RFC 9110, 9.2.2). *)
    let error meth =
      match (queue, e) with
      | `In_flight, Retry -> (
          match meth with
          | `GET | `HEAD | `OPTIONS | `TRACE | `PUT | `DELETE -> Retry
          | `POST | `PATCH | `CONNECT | `Other _ ->
              Failure "Cohttp_lwt failed to read response: connection closed")
      | _ -> e
    in
    (* A call stays in [in_flight] once its promise is resolved: when writing
       its request failed, or while the body of its response is read. *)
    Queue.iter
      (fun { meth; res; res_r; _ } ->
        if Lwt.is_sleeping res then Lwt.wakeup_later_exn res_r (error meth))
      q;
    Queue.clear q;
    Lwt_condition.broadcast_exn connection.condition e

  let close_with state connection =
    match connection.state with
    | Connecting channels ->
        connection.state <- state;
        Lwt.cancel channels;
        Lwt.on_success channels (fun (ic, oc) -> Net.close ic oc);
        Lwt_condition.broadcast connection.condition ()
    | Closing (ic, oc) | Full (ic, oc) ->
        connection.state <- state;
        Net.close ic oc;
        Lwt_condition.broadcast connection.condition ()
    | Half ic ->
        connection.state <- state;
        Net.close_in ic;
        Lwt_condition.broadcast connection.condition ()
    | Closed | Failed _ -> ()

  let close = close_with Closed

  let finalise connection =
    if connection.finalised then Lwt.return_unit
    else (
      connection.finalised <- true;
      connection.finalise connection)

  (* [shut connection state e] closes [connection] with [state], finalises it
     unless it already was, and fails its calls according to [e]. *)
  let shut connection state e =
    close_with state connection;
    Lwt.finalize
      (fun () -> finalise connection)
      (fun () ->
        queue_fail connection `In_flight e;
        queue_fail connection `Waiting e;
        Lwt.return_unit)

  let shutdown connection =
    match connection.state with
    | Connecting channels ->
        Lwt.async @@ fun () ->
        channels >>= fun channels ->
        connection.state <- Closing channels;
        Lwt.return_unit
    | Full channels -> connection.state <- Closing channels
    | Closing _ | Half _ | Closed | Failed _ -> ()

  let in_background f =
    Lwt.dont_wait f (fun exn ->
        Log.warn (fun m ->
            m "Finalising a connection: %s" (Printexc.to_string exn)))

  let cancelled { res; _ } =
    match Lwt.state res with Lwt.Fail Lwt.Canceled -> true | _ -> false

  (* [cancel connection request] handles the cancellation of [request]. If it
     was not sent, it only leaves the queue. Otherwise the calls after it would
     wait for its response: [connection] takes no more calls, and closes once
     the calls before it are done. *)
  let cancel connection request =
    let others =
      Seq.filter (( != ) request) (Queue.to_seq connection.waiting)
    in
    let waiting = Queue.of_seq others in
    let sent = Queue.length waiting = Queue.length connection.waiting in
    Queue.clear connection.waiting;
    Queue.transfer waiting connection.waiting;
    let is_next =
      match Queue.peek_opt connection.in_flight with
      | Some next -> next == request
      | None -> Queue.is_empty connection.waiting
    in
    if is_next then shut connection Closed Retry
    else if sent then (
      shutdown connection;
      finalise connection >>= fun () ->
      queue_fail connection `Waiting Retry;
      Lwt.return_unit)
    else (
      Lwt_condition.broadcast connection.condition ();
      Lwt.return_unit)

  let is_closed connection =
    match connection.state with
    | Full _ -> false
    | Connecting _ -> false
    | Closing _ | Half _ -> true
    | Closed | Failed _ -> true

  let rec reader ?(interim = 0) connection =
    match connection.state with
    | Connecting _ | Failed _ -> assert false
    | Closed -> Lwt.return_unit
    | Full (ic, _) | Closing (ic, _) | Half ic -> (
        Response.read ic >>= fun res ->
        let fail reason =
          let e = Failure ("Cohttp_lwt failed to read response: " ^ reason) in
          shut connection (Failed e) e
        in
        match res with
        | `Ok _ when Queue.is_empty connection.in_flight ->
            (* A response without a request, such as a 408 on an idle
               connection. RFC 9112, section 9.2: close the connection. *)
            shut connection Closed Retry
        | `Ok res when Cohttp.Response.Private.is_interim res ->
            (* An interim response precedes the final response to the same
               request (RFC 9110, section 15.2). *)
            if interim < Cohttp.Response.Private.max_interim then
              reader ~interim:(interim + 1) connection
            else fail "too many interim responses"
        | `Ok res ->
            if
              connection.persistent = `Unknown
              && Response.version res = `HTTP_1_1
              && not (Header.mem (Response.headers res) "Connection")
            then connection.persistent <- `True;
            (* don't take from queue yet, because body may still be in flight *)
            let { meth; res_r; _ } = Queue.peek connection.in_flight in

            (* A response header to a HEAD request is indistinguishable from a
             * response header to a GET request. Therefore look at the method. *)
            (if
               match Response.has_body res with
               | _ when meth = `HEAD -> false
               | `No -> false
               | `Yes | `Unknown -> true
             then (
               (* [Lwt_stream.closed] never resolves if the body cannot be
                  read to its end. *)
               let failed, fail = Lwt.wait () in
               let read_body_chunk body =
                 Lwt.catch
                   (fun () -> Response.read_body_chunk body)
                   (fun e ->
                     if Lwt.is_sleeping failed then Lwt.wakeup_later_exn fail e;
                     Lwt.reraise e)
               in
               let stream =
                 Body.create_stream read_body_chunk
                   (Response.make_body_reader res ic)
               in
               (* finalise could run in a thread different from the lwt main thread.
                * You may therefore not call into Lwt from a finaliser. *)
               let closed = ref false in
               Gc.finalise_last
                 (fun () ->
                   if not !closed then
                     Log.warn (fun m ->
                         m
                           "Body not consumed, leaking stream! Refer to \
                            https://github.com/mirage/ocaml-cohttp/issues/730 \
                            for additional details"))
                 stream;
               Lwt.wakeup_later res_r (res, Body.of_stream stream);
               Lwt.finalize
                 (fun () -> Lwt.choose [ Lwt_stream.closed stream; failed ])
                 (fun () ->
                   closed := true;
                   Lwt.return_unit))
             else (
               Lwt.wakeup_later res_r (res, `Empty);
               Lwt.return_unit))
            >>= fun () ->
            Queue.take connection.in_flight |> ignore;
            Lwt_condition.broadcast connection.condition ();
            if connection.persistent = `False then (
              close_with Closed connection;
              Lwt.return_unit)
            else if
              Option.fold ~none:false ~some:cancelled
                (Queue.peek_opt connection.in_flight)
            then shut connection Closed Retry
            else reader connection
        | `Eof -> (
            match connection.state with
            | Failed e ->
                (* Closed by [fail]: [e] is the cause of the end. *)
                shut connection (Failed e) e
            | Connecting _ | Full _ | Closing _ | Half _ | Closed ->
                shut connection Closed Retry)
        | `Invalid reason -> fail reason)

  let call connection ?headers ?(body = `Empty) ?(absolute_form = false) meth
      uri =
    let headers = match headers with Some h -> h | None -> Header.init () in
    match connection.state with
    | Connecting _ | Full _ ->
        let res, res_r = Lwt.task () in
        let request = { absolute_form; uri; meth; headers; body; res; res_r } in
        Queue.push request connection.waiting;
        Lwt.on_cancel res (fun () ->
            in_background (fun () -> cancel connection request));
        Lwt_condition.broadcast connection.condition ();
        res
    | Closing _ | Half _ | Closed | Failed _ -> raise Retry

  let rec writer connection =
    match connection.state with
    | Full _
      when Queue.is_empty connection.waiting
           || not
                (Queue.is_empty connection.in_flight
                || connection.persistent = `True) ->
        Lwt.try_bind
          (fun () -> Lwt_condition.wait connection.condition)
          (fun _ -> writer connection)
          (fun _ -> writer connection)
    | Closing (_ic, _oc) when Queue.is_empty connection.waiting ->
        (* uncomment when https://github.com/mirage/ocaml-conduit/pull/319 is released *)
        (*
      Net.close_out oc;
      connection.state <- Half ic;
      *)
        Lwt.return_unit
    | Full (_ic, oc) | Closing (_ic, oc) ->
        let ({ absolute_form; uri; meth; headers; body; res; res_r } as work) =
          Queue.take connection.waiting
        in
        (* In [in_flight] from now on, so that a failure of the writer fails
           it too. *)
        Queue.push work connection.in_flight;

        (* select encoding based on (1st) header or (2nd) body *)
        (match Header.get_transfer_encoding headers with
          | Unknown -> (
              match Body.transfer_encoding body with
              | Fixed _ as e -> Lwt.return (e, body)
              | Chunked as e when connection.persistent = `True ->
                  Lwt.return (e, body)
              | Chunked (* connection.persistent <> `True *) ->
                  (* We don't know yet whether chunked encoding is supported.
                   * Therefore use fixed length encoding. *)
                  Body.length body >>= fun (length, body) ->
                  Lwt.return (Cohttp.Transfer.Fixed length, body)
              | Unknown -> assert false)
          | e -> Lwt.return (e, body))
        >>= fun (encoding, body) ->
        let headers =
          if
            match connection.state with
            | _ when connection.persistent = `False -> true
            | Closing _ when Queue.is_empty connection.waiting -> true
            | _ -> false
          then Header.add_unless_exists headers "Connection" "close"
          else headers
        in

        let req = Request.make ~encoding ~meth ~headers ~absolute_form uri in

        Lwt.catch
          (fun () ->
            (* try *)
            Request.write ~flush:false
              (fun writer -> Body.write_body (Request.write_body writer) body)
              req oc)
          (fun e ->
            (* with *)
            (* uncomment when https://github.com/mirage/ocaml-conduit/pull/319 is released *)
            (*
          (try Net.close_out oc with _ -> ());
          connection.state <- Half ic;
          *)
            (* The reader may have closed the connection, and failed this
               call, meanwhile. *)
            shutdown connection;
            if Lwt.is_sleeping res then Lwt.wakeup_later_exn res_r e;
            queue_fail connection `Waiting Retry;
            Lwt.return_unit)
        >>= fun () ->
        if connection.persistent = `False then (
          (* uncomment when https://github.com/mirage/ocaml-conduit/pull/319 is released *)
          (*
        Net.close_out oc;
        connection.state <- Half ic;
        *)
          shutdown connection;
          queue_fail connection `Waiting Retry;
          Lwt.return_unit)
        else writer connection
    | Closed ->
        queue_fail connection `Waiting Retry;
        Lwt.return_unit
    | Failed e ->
        queue_fail connection `Waiting e;
        Lwt.return_unit
    | Half _ -> Lwt.return_unit
    | Connecting _ -> assert false

  (* [fail connection e] handles a failure [e] of the setup, the reader or the
     writer of [connection]. *)
  let fail connection e = in_background (fun () -> shut connection (Failed e) e)

  let create ?(finalise = fun _ -> Lwt.return_unit) ?persistent
      ?(ctx = Lazy.force Net.default_ctx) endp =
    let persistent =
      match persistent with
      | None -> `Unknown
      | Some true -> `True
      | Some false -> `False
    in
    let channels =
      Net.connect_endp ~ctx endp >>= fun (_, ic, oc) -> return (ic, oc)
    in
    let connection =
      {
        finalise;
        in_flight = Queue.create ();
        waiting = Queue.create ();
        state = Connecting channels;
        condition = Lwt_condition.create ();
        persistent;
        finalised = false;
      }
    in
    let on_failure = fail connection in
    Lwt.on_any channels
      (fun channels ->
        connection.state <- Full channels;
        Lwt.dont_wait (fun () -> reader connection) on_failure;
        Lwt.dont_wait (fun () -> writer connection) on_failure)
      on_failure;
    connection

  let create_tunnel ?(finalise = fun _ -> Lwt.return_unit)
      ?(ctx = Lazy.force Net.default_ctx) proxy remote_host =
    match proxy.state with
    | Full (ic, oc) ->
        let client = Net.tunnel remote_host (ic, oc) in
        let channels =
          Net.connect_client ~ctx client >>= fun (_, ic, oc) -> return (ic, oc)
        in
        (* No connection owns the channels of [proxy] if the setup fails. *)
        Lwt.on_failure channels (fun _ -> close proxy);
        let connection =
          {
            finalise;
            in_flight = Queue.create ();
            waiting = Queue.create ();
            state = Connecting channels;
            condition = Lwt_condition.create ();
            persistent = `True;
            finalised = false;
          }
        in
        let on_failure = fail connection in
        Lwt.on_any channels
          (fun channels ->
            connection.state <- Full channels;
            Lwt.dont_wait (fun () -> reader connection) on_failure;
            Lwt.dont_wait (fun () -> writer connection) on_failure)
          on_failure;
        connection
    | _ -> failwith "Proxy connection wasn't in right state."

  let connect ?finalise ?persistent ?ctx uri =
    let connection = create ?finalise ?persistent ?ctx uri in
    match connection.state with
    | Connecting channels -> channels >>= fun _ -> Lwt.return connection
    | _ -> Lwt.return connection
end
