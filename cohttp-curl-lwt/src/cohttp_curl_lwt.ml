(* {[
   Copyright (c) 2003, Lars Nilsson, <lars@quantumchamaeleon.com>
   Copyright (c) 2009, ygrek, <ygrek@autistici.org>

   Permission is hereby granted, free of charge, to any person obtaining
   a copy of this software and associated documentation files (the
   "Software"), to deal in the Software without restriction, including
   without limitation the rights to use, copy, modify, merge, publish,
   distribute, sublicense, and/or sell copies of the Software, and to
   permit persons to whom the Software is furnished to do so, subject to
   the following conditions:

   The above copyright notice and this permission notice shall be
   included in all copies or substantial portions of the Software.

   THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND,
   EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF
   MERCHANTABILITY, FITNESS FOR A PARTICULAR PURPOSE AND
   NONINFRINGEMENT. IN NO EVENT SHALL THE AUTHORS OR COPYRIGHT HOLDERS BE
   LIABLE FOR ANY CLAIM, DAMAGES OR OTHER LIABILITY, WHETHER IN AN ACTION
   OF CONTRACT, TORT OR OTHERWISE, ARISING FROM, OUT OF OR IN CONNECTION
   WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE SOFTWARE.
   ]} *)

module Cohttp_curl = Cohttp_curl.Private
module Sink = Cohttp_curl.Sink
module Source = Cohttp_curl.Source
module Error = Cohttp_curl.Error
open Lwt.Infix

module Context = struct
  type t = {
    mt : Curl.Multi.mt;
    wakeners : (Curl.t, Curl.curlCode Lwt.u) Hashtbl.t;
    all_events : (Unix.file_descr, Lwt_engine.event list) Hashtbl.t;
    mutable timer_event : Lwt_engine.event;
  }

  let unregister t curl =
    if Hashtbl.mem t.wakeners curl then (
      Hashtbl.remove t.wakeners curl;
      Curl.Multi.remove t.mt curl;
      true)
    else false

  let create () =
    (* Most of this is taken from https://github.com/ygrek/ocurl/blob/master/curl_lwt.ml *)
    let t =
      {
        mt = Curl.Multi.create ();
        wakeners = Hashtbl.create 32;
        all_events = Hashtbl.create 32;
        timer_event = Lwt_engine.fake_event;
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
              Lwt.wakeup_later w code);
          finished ()
    in
    (* A multi error leaves all pending transfers in an uncertain state.
       A handle need not have a socket at registration, and connections can
       be shared. Detach every handle before resuming any of the callers. *)
    let fail_pending exn =
      let pending = Hashtbl.fold (fun h w acc -> (h, w) :: acc) t.wakeners [] in
      Hashtbl.clear t.wakeners;
      List.iter
        (fun (h, _) ->
          try Curl.Multi.remove t.mt h
          with Curl.Multi.CError _ | Curl.Multi.Error _ -> ())
        pending;
      List.iter (fun (_, w) -> Lwt.wakeup_later_exn w exn) pending
    in
    let handle f =
      match f () with () -> finished () | exception exn -> fail_pending exn
    in
    let on_readable fd _ =
      handle (fun () -> ignore (Curl.Multi.action t.mt fd EV_IN))
    in
    let on_writable fd _ =
      handle (fun () -> ignore (Curl.Multi.action t.mt fd EV_OUT))
    in
    let on_timer _ =
      Lwt_engine.stop_event t.timer_event;
      (* [action_timeout'] only exists since curl 0.10.1. *)
      handle (fun () -> (Curl.Multi.action_timeout [@alert "-deprecated"]) t.mt)
    in
    Curl.Multi.set_timer_function t.mt (fun timeout ->
        Lwt_engine.stop_event t.timer_event;
        t.timer_event <-
          (if timeout < 0 then Lwt_engine.fake_event
           else
             Lwt_engine.on_timer (float_of_int timeout /. 1000.) false on_timer));
    Curl.Multi.set_socket_function t.mt (fun fd what ->
        (match Hashtbl.find_opt t.all_events fd with
        | None -> ()
        | Some events ->
            List.iter Lwt_engine.stop_event events;
            Hashtbl.remove t.all_events fd);
        let events =
          match what with
          | POLL_REMOVE | POLL_NONE -> []
          | POLL_IN -> [ Lwt_engine.on_readable fd (on_readable fd) ]
          | POLL_OUT -> [ Lwt_engine.on_writable fd (on_writable fd) ]
          | POLL_INOUT ->
              [
                Lwt_engine.on_readable fd (on_readable fd);
                Lwt_engine.on_writable fd (on_writable fd);
              ]
        in
        match events with [] -> () | _ -> Hashtbl.add t.all_events fd events);
    t

  let register t curl wk =
    Curl.Multi.add t.mt curl;
    Hashtbl.add t.wakeners curl wk
end

module Method = Http.Method
module Header = Http.Header

module Response = struct
  type 'a t = {
    curl : Curl.t;
    response : (Http.Response.t, Error.t) result Lwt.t;
    body : ('a, Error.t) result Lwt.t;
  }

  let response t = t.response
  let body t = t.body

  module Expert = struct
    let curl t = t.curl
  end
end

module Request = struct
  type 'a t = {
    wk_body : Curl.curlCode Lwt.u;
    wt_body : Curl.curlCode Lwt.t;
    wt_response : (Http.Response.t, Error.t) result Lwt.t;
    wk_response : (Http.Response.t, Error.t) result Lwt.u;
    base : 'a Cohttp_curl.Request.t;
  }

  module Expert = struct
    let curl t = Cohttp_curl.Request.curl t.base
  end

  let create (type a) ?timeout_ms ?headers method_ ~uri ~input
      ~(output : a Sink.t) : a t =
    let wt_response, wk_response = Lwt.wait () in
    let wt_body, wk_body = Lwt.wait () in
    let wt_response = Lwt.protected wt_response in
    let wt_body = Lwt.protected wt_body in
    let base =
      Cohttp_curl.Request.create ?timeout_ms ?headers method_ ~uri ~input
        ~output ~on_response:(fun resp ->
          if Lwt.is_sleeping wt_response then
            Lwt.wakeup_later wk_response (Ok resp))
    in
    { base; wt_response; wk_body; wt_body; wk_response }
end

let submit (type a) context (request : a Request.t) : a Response.t =
  let curl = Cohttp_curl.Request.curl request.base in
  let cancel () =
    if Context.unregister context curl then (
      Lwt.cancel request.wt_response;
      Lwt.cancel request.wt_body)
  in
  Lwt.on_cancel request.wt_response cancel;
  Lwt.on_cancel request.wt_body cancel;
  Lwt.on_failure request.wt_body (fun exn ->
      if Lwt.is_sleeping request.wt_response then
        Lwt.wakeup_later_exn request.wk_response exn);
  Context.register context curl request.wk_body;
  let body =
    request.wt_body >|= function
    | Curl.CURLE_OK when not (Lwt.is_sleeping request.wt_response) ->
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
        (* A transfer can fail after the response headers were delivered. *)
        if Lwt.is_sleeping request.wt_response then
          Lwt.wakeup_later request.wk_response error;
        error
  in
  { Response.body; response = request.wt_response; curl }
