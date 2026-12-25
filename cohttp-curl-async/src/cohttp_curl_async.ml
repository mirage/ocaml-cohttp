open Async_kernel
module Time = Core.Time_float
module Fd = Async_unix.Fd
module Clock = Async_unix.Clock
module Cohttp_curl = Cohttp_curl.Private
module Sink = Cohttp_curl.Sink
module Source = Cohttp_curl.Source
module Error = Cohttp_curl.Error

module Context = struct
  type fd_events = {
    fd : Fd.t;
    mutable read : unit Ivar.t option;
    mutable write : unit Ivar.t option;
  }

  type t = {
    mt : Curl.Multi.mt;
    wakeners : (Curl.t, Curl.curlCode Ivar.t) Hashtbl.t;
    all_events : (Unix.file_descr, fd_events) Hashtbl.t;
    mutable timeout : (unit, unit) Clock.Event.t option;
  }

  let create () =
    let t =
      {
        mt = Curl.Multi.create ();
        wakeners = Hashtbl.create 32;
        all_events = Hashtbl.create 32;
        timeout = None;
      }
    in
    let rec finished () =
      match Curl.Multi.remove_finished t.mt with
      | None -> ()
      | Some (h, code) ->
          (match Hashtbl.find_opt t.wakeners h with
          | None -> ()
          | Some w ->
              Hashtbl.remove t.wakeners h;
              Ivar.fill_exn w code);
          finished ()
    in
    let on_timer () =
      (* [action_timeout'] only exists since curl 0.10.1. *)
      (Curl.Multi.action_timeout [@alert "-deprecated"]) t.mt;
      finished ()
    in
    Curl.Multi.set_timer_function t.mt (fun timeout ->
        (match t.timeout with
        | None -> ()
        | Some event -> Clock.Event.abort_if_possible event ());
        t.timeout <-
          (if timeout < 0 then None
           else
             let duration = Time.Span.of_ms (float_of_int timeout) in
             Some (Clock.Event.run_after duration on_timer ())));
    Curl.Multi.set_socket_function t.mt (fun socket what ->
        let needs_read = what = Curl.Multi.POLL_IN || what = POLL_INOUT in
        let needs_write = what = POLL_OUT || what = POLL_INOUT in
        let current =
          match Hashtbl.find_opt t.all_events socket with
          | Some events -> Some events
          | None when not (needs_read || needs_write) -> None
          | None ->
              (* Curl may close and reuse [socket] before Async finishes
                 removing its watcher. Give the scheduler its own descriptor,
                 but always report readiness on curl's original socket. *)
              let copy = Unix.dup ~cloexec:true socket in
              let fd =
                Fd.create ~avoid_setting_nonblock:true (Fd.Kind.Socket `Active)
                  copy (Base.Info.createf "curl")
              in
              let events = { fd; read = None; write = None } in
              Hashtbl.add t.all_events socket events;
              Some events
        in
        Option.iter
          (fun events ->
            let update interrupt needed direction action =
              match (interrupt, needed) with
              | Some stop, false ->
                  Ivar.fill_exn stop ();
                  None
              | None, true ->
                  let stop = Ivar.create () in
                  let ready () =
                    if not (Ivar.is_full stop) then (
                      ignore (Curl.Multi.action t.mt socket action);
                      finished ())
                  in
                  don't_wait_for
                    ( Fd.interruptible_every_ready_to events.fd direction
                        ~interrupt:(Ivar.read stop) ready ()
                    >>| function
                      | `Closed | `Interrupted -> ()
                      | `Bad_fd | `Unsupported ->
                          failwith "Cannot watch curl socket" );
                  Some stop
              | _ -> interrupt
            in
            events.read <- update events.read needs_read `Read Curl.Multi.EV_IN;
            events.write <-
              update events.write needs_write `Write Curl.Multi.EV_OUT;
            if not (needs_read || needs_write) then (
              Hashtbl.remove t.all_events socket;
              don't_wait_for
                (Fd.close events.fd
                   ~file_descriptor_handling:
                     (Close_file_descriptor Do_not_shutdown_socket))))
          current);
    t

  let unregister t curl =
    match Hashtbl.find_opt t.wakeners curl with
    | None -> ()
    | Some ready ->
        Hashtbl.remove t.wakeners curl;
        Curl.Multi.remove t.mt curl;
        Ivar.fill_if_empty ready Curl.CURLE_ABORTED_BY_CALLBACK

  let register t curl wk =
    Hashtbl.add t.wakeners curl wk;
    Curl.Multi.add t.mt curl
end

module Method = Http.Method
module Header = Http.Header

module Response = struct
  type 'a t = {
    curl : Curl.t;
    response : (Http.Response.t, Error.t) result Deferred.t;
    body : ('a, Error.t) result Deferred.t;
    context : Context.t;
  }

  let response t = t.response
  let body t = t.body
  let cancel t = Context.unregister t.context t.curl

  module Expert = struct
    let curl t = t.curl
  end
end

module Request = struct
  type 'a t = {
    body_ready : Curl.curlCode Ivar.t;
    response_ready : (Http.Response.t, Error.t) result Ivar.t;
    base : 'a Cohttp_curl.Request.t;
  }

  module Expert = struct
    let curl t = Cohttp_curl.Request.curl t.base
  end

  let create (type a) ?timeout ?headers method_ ~uri ~(input : Source.t)
      ~(output : a Sink.t) : a t =
    let response_ready = Ivar.create () in
    let body_ready = Ivar.create () in
    let base =
      let timeout_ms =
        Option.map
          (fun timeout ->
            let ms = Time.Span.to_ms timeout in
            if
              (not (Float.is_finite ms))
              || ms < 0.
              || ms >= float_of_int max_int
            then invalid_arg "Invalid curl timeout";
            (* Zero disables the timeout in libcurl. *)
            int_of_float (ceil ms))
          timeout
      in
      Cohttp_curl.Request.create ?timeout_ms ?headers method_ ~uri ~input
        ~output ~on_response:(fun response ->
          Ivar.fill_if_empty response_ready (Ok response))
    in
    { base; response_ready; body_ready }
end

let submit (type a) context (request : a Request.t) : a Response.t =
  let curl = Cohttp_curl.Request.curl request.base in
  Context.register context curl request.body_ready;
  let body =
    Ivar.read request.body_ready >>| function
    | Curl.CURLE_OK when Ivar.is_full request.response_ready ->
        Ok (Cohttp_curl.Request.body request.base : a)
    | code ->
        let error =
          Error
            (Error.create
               (match code with
               (* curl accepts headers that the server cut short. *)
               | CURLE_OK -> CURLE_FTP_WEIRD_SERVER_REPLY
               | code -> code))
        in
        (* Cancellation and transfer failures can follow response headers. *)
        Ivar.fill_if_empty request.response_ready error;
        error
  in
  { Response.body; context; response = Ivar.read request.response_ready; curl }
