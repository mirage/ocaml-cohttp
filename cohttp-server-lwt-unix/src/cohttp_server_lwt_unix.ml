(*{{{ Copyright (c) 2012-2014 Anil Madhavapeddy <anil@recoil.org>
 *
 * Permission to use, copy, modify, and distribute this software for any
 * purpose with or without fee is hereby granted, provided that the above
 * copyright notice and this permission notice appear in all copies.
 *
 * THE SOFTWARE IS PROVIDED "AS IS" AND THE AUTHOR DISCLAIMS ALL WARRANTIES
 * WITH REGARD TO THIS SOFTWARE INCLUDING ALL IMPLIED WARRANTIES OF
 * MERCHANTABILITY AND FITNESS. IN NO EVENT SHALL THE AUTHOR BE LIABLE FOR
 * ANY SPECIAL, DIRECT, INDIRECT, OR CONSEQUENTIAL DAMAGES OR ANY DAMAGES
 * WHATSOEVER RESULTING FROM LOSS OF USE, DATA OR PROFITS, WHETHER IN AN
 * ACTION OF CONTRACT, NEGLIGENCE OR OTHER TORTIOUS ACTION, ARISING OUT OF
 * OR IN CONNECTION WITH THE USE OR PERFORMANCE OF THIS SOFTWARE.
 *
  }}}*)

open Lwt.Syntax
open Lwt.Infix

let src =
  Logs.Src.create "cohttp.server.lwt.unix" ~doc:"Cohttp lightweight Lwt server"

module Log = (val Logs.src_log src : Logs.LOG)

(* As in Cohttp_lwt_unix: by default, writing to a client that is gone ends the
   program. *)
let () = if Sys.os_type <> "Win32" then Sys.(set_signal sigpipe Signal_ignore)

module Body = struct
  module Substring = struct
    type t = { base : string; pos : int; len : int }
  end

  module Encoding = struct
    type t = Fixed of int64 | Chunked

    let fixed i = Fixed i
    let chunked = Chunked
  end

  type t =
    Encoding.t
    * [ `String of string | `Stream of unit -> Substring.t option Lwt.t ]

  let encoding = fst

  let string ?encoding s =
    let encoding =
      match encoding with
      | Some s -> s
      | None -> Encoding.Fixed (Int64.of_int (String.length s))
    in
    (encoding, `String s)

  let stream ?(encoding = Encoding.Chunked) f : t = (encoding, `Stream f)
  let chunk_size = 4096

  (* An empty chunk would end the body. *)
  let write_chunk oc (sub : Substring.t) =
    if sub.len = 0 then Lwt.return_unit
    else
      let* () = Lwt_io.write oc (Printf.sprintf "%x\r\n" sub.len) in
      let* () = Lwt_io.write_from_string_exactly oc sub.base sub.pos sub.len in
      Lwt_io.write oc "\r\n"

  (* The last chunk, without trailer fields (RFC 9112, section 7.1). *)
  let write_last_chunk oc = Lwt_io.write oc "0\r\n\r\n"

  let next_chunk base ~pos =
    let len = String.length base in
    if pos >= len then None
    else Some { Substring.base; pos; len = min chunk_size (len - pos) }

  let rec write_string_as_chunks oc s ~pos =
    match next_chunk s ~pos with
    | None -> write_last_chunk oc
    | Some chunk ->
        let* () = write_chunk oc chunk in
        let pos = pos + chunk.len in
        write_string_as_chunks oc s ~pos

  (* The stream of a response failed, and not its connection. *)
  exception Stream_failure of exn

  let next f = Lwt.catch f (fun exn -> Lwt.fail (Stream_failure exn))

  let rec write_fixed_stream oc f =
    next f >>= function
    | None -> Lwt.return_unit
    | Some { Substring.base; pos; len } ->
        let* () = Lwt_io.write_from_string_exactly oc base pos len in
        write_fixed_stream oc f

  let rec write_chunks_stream oc f =
    next f >>= function
    | None -> write_last_chunk oc
    | Some chunk ->
        let* () = write_chunk oc chunk in
        write_chunks_stream oc f

  let write ((encoding, body) : t) oc =
    match body with
    | `String s -> (
        match encoding with
        | Fixed _ -> Lwt_io.write oc s
        | Chunked -> write_string_as_chunks oc s ~pos:0)
    | `Stream f -> (
        match encoding with
        | Fixed _ -> write_fixed_stream oc f
        | Chunked -> write_chunks_stream oc f)
end

module Input_channel = struct
  module Bytebuffer = Http_bytebuffer.Bytebuffer

  module Refill =
    Bytebuffer.Make
      (struct
        include Lwt

        let ( >>| ) = ( >|= )
      end)
      (struct
        type src = Lwt_io.input_channel

        let rec refill ic buf ~pos ~len =
          let open Lwt.Infix in
          if Lwt_io.is_closed ic then Lwt.return `Eof
          else
            Lwt.catch
              (fun () ->
                Lwt_io.direct_access ic (fun da ->
                    let available = da.da_max - da.da_ptr in
                    if available = 0 then
                      let+ read = da.da_perform () in
                      if read = 0 then `Eof else `Refill
                    else
                      let read_len = min available len in
                      Lwt_bytes.blit_to_bytes da.da_buffer da.da_ptr buf pos
                        read_len;
                      da.da_ptr <- da.da_ptr + read_len;
                      Lwt.return (`Ok read_len)))
              (function
                | (Unix.Unix_error _ | Lwt_io.Channel_closed _) as exn ->
                    Log.info (fun m ->
                        m "Cannot read the input: %s" (Printexc.to_string exn));
                    Lwt.return `Eof
                | exn -> raise exn)
            >>= function
            (* [ic] stays open: closing it would close the socket, while the
               client may still read the response. *)
            | (`Eof | `Ok _) as result -> Lwt.return result
            | `Refill -> refill ic buf ~pos ~len
      end)

  type t = { buf : Bytebuffer.t; ic : Lwt_io.input_channel }

  let create ?(buf_len = 0x4000) ic = { buf = Bytebuffer.create buf_len; ic }
  let read_line_opt t = Refill.read_line t.buf t.ic
  let read t count = Refill.read t.buf t.ic count
  let refill t = Refill.refill t.buf t.ic
  let remaining t = Bytebuffer.length t.buf

  let with_input_buffer (t : t) ~f =
    let buf = Bytebuffer.unsafe_buf t.buf in
    let pos = Bytebuffer.pos t.buf in
    let len = Bytebuffer.length t.buf in
    let res, consumed = f (Bytes.unsafe_to_string buf) ~pos ~len in
    Bytebuffer.drop t.buf consumed;
    res

  let with_input_buffer' (t : t) ~f =
    let buf = Bytebuffer.unsafe_buf t.buf in
    let pos = Bytebuffer.pos t.buf in
    let len = Bytebuffer.length t.buf in
    let+ res, consumed = f (Bytes.unsafe_to_string buf) ~pos ~len in
    Bytebuffer.drop t.buf consumed;
    res
end

module Context = struct
  (* [Answering] stays once the response is sent. *)
  type response = Unanswered | Answering | Not_sent of exn

  type t = {
    request : Http.Request.t;
    ic : Input_channel.t;
    oc : Lwt_io.output_channel;
    body_encoding : Body.Encoding.t option; (* [None] without a body. *)
    mutable body_claimed : bool; (* The body is being read, or was read. *)
    (* Whether the end of the body was reached, once this is known. *)
    body_read : bool Lwt.t;
    body_read_u : bool Lwt.u;
    mutable client_failed : bool; (* It is gone, or its body is invalid. *)
    mutable response : response;
    (* The response, once it is flushed, or [None] if it could not be sent. *)
    response_sent : Http.Response.t option Lwt.t;
    response_send : Http.Response.t option Lwt.u;
  }

  let request t = t.request

  let create request ic oc =
    let body_encoding =
      match Http.Header.get_transfer_encoding request.Http.Request.headers with
      | Chunked -> Some Body.Encoding.Chunked
      | Fixed 0L | Unknown -> None
      | Fixed length -> Some (Fixed length)
    in
    let body_read, body_read_u = Lwt.wait () in
    let response_sent, response_send = Lwt.wait () in
    {
      request;
      ic;
      oc;
      body_encoding;
      body_claimed = false;
      body_read;
      body_read_u;
      client_failed = false;
      response = Unanswered;
      response_sent;
      response_send;
    }

  let rec step_fixed t ~(f : Body.Substring.t -> _ -> _ Lwt.t) ~init ~left :
      (_ * int64) option Lwt.t =
    if left = 0L then Lwt.return_none
    else if Input_channel.remaining t.ic = 0 then
      Input_channel.refill t.ic >>= function
      | `Ok -> step_fixed t ~f ~init ~left
      | `Eof -> Lwt.fail_with "Unexpected end of fixed-length body"
    else
      let+ res =
        Input_channel.with_input_buffer' t.ic ~f:(fun base ~pos ~len ->
            let len = Int64.to_int (min left (Int64.of_int len)) in
            let+ acc = f { Body.Substring.base; pos; len } init in
            ((acc, Int64.sub left (Int64.of_int len)), len))
      in
      Some res

  let invalid_chunked_body msg =
    Lwt.fail_with ("invalid chunked request body: " ^ msg)

  let rec read_chunk_data t ~f ~init size =
    if size = 0 then Lwt.return init
    else
      Input_channel.read t.ic size >>= function
      | "" -> invalid_chunked_body "unexpected end of input"
      | base ->
          let len = String.length base in
          let* init = f { Body.Substring.base; pos = 0; len } init in
          read_chunk_data t ~f ~init (size - len)

  (* As in the other cohttp servers. *)
  let max_trailers = 16 * 1024

  let rec read_trailers ?(left = max_trailers) t =
    Input_channel.read_line_opt t.ic >>= function
    | None -> invalid_chunked_body "unexpected end of input"
    | Some "" -> Lwt.return_unit
    | Some trailer ->
        let left = left - String.length trailer - 2 in
        if left < 0 then invalid_chunked_body "trailers too large"
        else read_trailers ~left t

  (* RFC 9112 section 7.1. Fails if the body is malformed or truncated. *)
  let step_chunked :
      'a.
      t ->
      f:(Body.Substring.t -> 'acc -> 'acc Lwt.t) ->
      init:'acc ->
      'acc option Lwt.t =
   fun t ~f ~init ->
    Input_channel.read_line_opt t.ic >>= function
    | None -> invalid_chunked_body "unexpected end of input"
    | Some line -> (
        match Http.Private.Parser.parse_chunk_length (line ^ "\r\n") with
        | Error (Msg msg) -> invalid_chunked_body msg
        | Error Partial -> invalid_chunked_body "invalid chunk size"
        | Ok (0L, _) ->
            let+ () = read_trailers t in
            None
        | Ok (size, _) -> (
            let* init = read_chunk_data t ~f ~init (Int64.to_int size) in
            Input_channel.read_line_opt t.ic >>= function
            | Some "" -> Lwt.return_some init
            | _ -> invalid_chunked_body "missing CRLF after chunk data"))

  let read_body t (encoding : Body.Encoding.t) ~init ~f =
    match encoding with
    | Fixed i ->
        let rec loop init left =
          step_fixed t ~f ~init ~left >>= function
          | None -> Lwt.return init
          | Some (acc, left) -> loop acc left
        in
        loop init i
    | Chunked ->
        let rec loop init =
          step_chunked t ~f ~init >>= function
          | None -> Lwt.return init
          | Some acc -> loop acc
        in
        loop init

  let with_body t ~init ~f =
    match t.body_encoding with
    | None -> Lwt.return init
    | Some _ when t.body_claimed ->
        Lwt.fail (Invalid_argument "The request body has already been read")
    | Some encoding ->
        t.body_claimed <- true;
        Lwt.try_bind
          (fun () -> read_body t encoding ~init ~f)
          (fun acc ->
            Lwt.wakeup_later t.body_read_u true;
            Lwt.return acc)
          (fun exn ->
            (match exn with Failure _ -> t.client_failed <- true | _ -> ());
            Lwt.wakeup_later t.body_read_u false;
            Lwt.fail exn)

  let read_body t =
    let+ buf =
      with_body t ~init:(Buffer.create 128)
        ~f:(fun { Body.Substring.base; pos; len } acc ->
          Buffer.add_substring acc base pos len;
          Lwt.return acc)
    in
    Buffer.contents buf

  let discard_body t = with_body t ~init:() ~f:(fun _ () -> Lwt.return_unit)

  (* How much the server skips of a request body that the handler has not read,
     as the other cohttp servers do. *)
  let max_unread_body = 256 * 1024

  exception Unread_body_too_large

  let skip_body t =
    Lwt.catch
      (fun () ->
        let+ (_ : int) =
          with_body t ~init:max_unread_body
            ~f:(fun { Body.Substring.len; _ } left ->
              if len > left then Lwt.fail Unread_body_too_large
              else Lwt.return (left - len))
        in
        ())
      (function
        (* [body_read] is false. *)
        | (Failure _ | Unread_body_too_large) as exn ->
            Log.info (fun m ->
                m "Cannot skip the request body: %s" (Printexc.to_string exn));
            Lwt.return_unit
        | exn -> Lwt.fail exn)

  let write_response t (response : Http.Response.t) (body : Body.t) =
    let headers =
      let encoding =
        match (Body.encoding body : Body.Encoding.t) with
        | Fixed i -> Http.Transfer.Fixed i
        | Chunked -> Chunked
      in
      Http.Header.add_transfer_encoding response.headers encoding
    in
    let* () = Lwt_io.write t.oc (Http.Version.to_string response.version) in
    let* () = Lwt_io.write_char t.oc ' ' in
    let* () = Lwt_io.write t.oc (Http.Status.to_string response.status) in
    let* () = Lwt_io.write t.oc "\r\n" in
    let* () = Lwt_io.write t.oc (Http.Header.to_string headers) in
    let* () = Body.write body t.oc in
    Lwt_io.flush t.oc

  let respond t response body =
    match t.response with
    | Not_sent exn ->
        (* A part of the first response may be written already. *)
        Lwt.fail exn
    | Answering ->
        Lwt.fail (Invalid_argument "The request has already been answered")
    | Unanswered ->
        t.response <- Answering;
        Lwt.try_bind
          (fun () -> write_response t response body)
          (fun () ->
            Lwt.wakeup_later t.response_send (Some response);
            Lwt.return_unit)
          (fun exn ->
            let exn =
              match exn with
              | Body.Stream_failure exn -> exn
              | Unix.Unix_error _ | Lwt_io.Channel_closed _ ->
                  t.client_failed <- true;
                  exn
              | exn -> exn
            in
            t.response <- Not_sent exn;
            Lwt.wakeup_later t.response_send None;
            Lwt.fail exn)
end

type on_exn = Hook | Callback of (exn -> unit)
type t = { callback : Context.t -> unit Lwt.t; on_exn : on_exn }

let create ?on_exn callback =
  let on_exn = match on_exn with None -> Hook | Some f -> Callback f in
  { on_exn; callback }

(* [buffered] is the length of the input buffer at the previous partial parse.
   A refill that adds nothing means that the buffer is full. *)
let rec read_request ?(buffered = -1) ic =
  let result =
    Input_channel.with_input_buffer ic ~f:(fun buf ~pos ~len ->
        match Http.Private.Parser.parse_request ~pos ~len buf with
        | Ok (req, consumed) -> (`Ok req, consumed)
        | Error Partial -> (`Partial len, 0)
        | Error (Msg msg) -> (`Invalid msg, 0))
  in
  match result with
  | `Partial len when len = buffered ->
      Lwt.return (`Error "Request header too large")
  | `Partial len -> (
      Input_channel.refill ic >>= function
      | `Ok -> read_request ~buffered:len ic
      | `Eof -> Lwt.return `Eof)
  | `Ok req -> Lwt.return (`Ok req)
  | `Invalid msg -> Lwt.return (`Error msg)

(* The failures of a handler. *)
let handle_exn on_exn (context : Context.t) exn =
  match on_exn with
  | Hook when context.client_failed ->
      (* A client must not stop the program, as the default hook does. *)
      Log.info (fun m ->
          m "Failure after a client error: %s" (Printexc.to_string exn))
  | Hook -> !Lwt.async_exception_hook exn
  | Callback f -> ( try f exn with exn -> !Lwt.async_exception_hook exn)

(* The response of the handler, or [None] if there will be none. A handler can
   answer after it has returned, unless the request body cannot be read: it has
   probably given up. *)
let wait_response (context : Context.t) handled =
  let no_response =
    let* gives_up =
      handled >>= function
      | `Failed -> Lwt.return_true
      | `Returned -> context.body_read >|= not
    in
    match context.response with
    | Unanswered when gives_up -> Lwt.return_none
    | Unanswered | Answering | Not_sent _ -> context.response_sent
  in
  Lwt.choose [ context.response_sent; no_response ]

(* Whether the end of the request body, which the next request follows, was
   reached. The handler can read the body until it is done, even after the
   response. *)
let wait_body (context : Context.t) handled =
  match context.body_encoding with
  | None -> Lwt.return_true
  | Some _ ->
      let* () =
        if context.body_claimed then Lwt.return_unit
        else
          let* (_ : [ `Failed | `Returned ]) = handled in
          if context.body_claimed then Lwt.return_unit
          else Context.skip_body context
      in
      context.body_read

(* Whether the connection can go on after this request. *)
let handle_request { callback; on_exn } (context : Context.t) =
  (* Cancelling the connection does not cancel the handler. *)
  let handled =
    Lwt.no_cancel
      (Lwt.catch
         (fun () ->
           let+ () = callback context in
           `Returned)
         (fun exn ->
           handle_exn on_exn context exn;
           Lwt.return `Failed))
  in
  wait_response context handled >>= function
  | None -> Lwt.return_false
  | Some response -> (
      let+ body_read = wait_body context handled in
      body_read
      && Http.Request.is_keep_alive context.request
      &&
      match Http.Header.connection (Http.Response.headers response) with
      | Some `Keep_alive -> true
      | Some `Close | Some (`Unknown _) -> false
      | None -> Http.Response.version response = `HTTP_1_1)

let handle_connection t (input, oc) =
  let rec loop ic =
    read_request ic >>= function
    | `Eof -> Lwt_io.close input
    | `Error reason ->
        Log.info (fun m -> m "Invalid request: %s" reason);
        Lwt.return_unit
    | `Ok request ->
        let* continue = handle_request t (Context.create request ic oc) in
        if continue then loop ic else Lwt.return_unit
  in
  loop (Input_channel.create input)
