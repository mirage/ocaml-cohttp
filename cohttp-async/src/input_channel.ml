open! Core
open! Async

module Bytebuffer = struct
  module Bytebuffer = Http_bytebuffer.Bytebuffer
  include Bytebuffer

  include
    Bytebuffer.Make
      (Deferred)
      (struct
        type src = Reader.t

        (* [Reader.read] raises if [len] is 0, which means that the buffer is
           full. The parser of a request head sees that nothing was added. *)
        let refill reader buf ~pos ~len =
          if len = 0 then return (`Ok 0) else Reader.read reader ~pos ~len buf
      end)
end

type t = { buf : Bytebuffer.t; reader : Reader.t }

let create ?(buf_len = 0x4000) reader =
  { buf = Bytebuffer.create buf_len; reader }

let read_line_opt t = Bytebuffer.read_line t.buf t.reader
let read t count = Bytebuffer.read t.buf t.reader count
let refill t = Bytebuffer.refill t.buf t.reader

let with_input_buffer t ~f =
  let buf = Bytebuffer.unsafe_buf t.buf in
  let pos = Bytebuffer.pos t.buf in
  let len = Bytebuffer.length t.buf in
  let res, consumed =
    f (Bytes.unsafe_to_string ~no_mutation_while_string_reachable:buf) ~pos ~len
  in
  Bytebuffer.drop t.buf consumed;
  res

let is_closed t = Reader.is_closed t.reader
let close t = Reader.close t.reader
let close_finished t = Reader.close_finished t.reader

(* Starts with what is already buffered. *)
let rec transfer t writer =
  let payload =
    with_input_buffer t ~f:(fun buf ~pos ~len ->
        (String.sub buf ~pos ~len, len))
  in
  Pipe.write_if_open writer payload >>= fun () ->
  if Pipe.is_closed writer || is_closed t then return ()
  else refill t >>= function `Eof -> return () | `Ok -> transfer t writer

(* The reader of [ic] stays open at the end of the input: closing it would close
   the socket, while the response may not be sent yet. *)
let to_reader info ic =
  Reader.of_pipe info
    (Pipe.create_reader ~close_on_exception:true (transfer ic))
