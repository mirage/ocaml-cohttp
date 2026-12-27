(*{{{ Copyright (c) 2012 Anil Madhavapeddy <anil@recoil.org>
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

open Transfer

module Make (IO : S.IO) = struct
  open IO

  type reader = unit -> Transfer.chunk IO.t
  type writer = string -> unit IO.t

  module Chunked = struct
    let remaining_length chunk remaining =
      let read_len = Int64.of_int (String.length chunk) in
      Int64.sub remaining read_len

    let read_chunk ic size =
      let max_read_len = Int64.of_int 0x8000 in
      let len = min size max_read_len in
      read ic (Int64.to_int len)

    (* A malformed or truncated chunked body is an error rather than the end
       of the body, so that the rest of the stream is not read as the next
       message. [remaining] becomes negative so that later reads fail too. *)
    let fail ~remaining msg =
      remaining := -1L;
      failwith ("Malformed chunked body: " ^ msg)

    (* The same limit as for the header lines. *)
    let max_trailers = 16 * 1024

    (* [None] is the end of input or a line that does not end in CRLF. What
       follows such a line must not be read as the next message. *)
    let rec junk_until_empty_line ?(left = max_trailers) ~remaining ic =
      read_line ic >>= function
      | None -> fail ~remaining "invalid or missing trailer line"
      | Some "" -> return Done
      | Some trailer ->
          let left = left - String.length trailer - 2 in
          if left < 0 then fail ~remaining "trailers too large"
          else junk_until_empty_line ~left ~remaining ic

    let read ~remaining ic () =
      (* read between 0 and 32Kbytes of a chunk *)
      let read_chunk_fragment () =
        read_chunk ic !remaining >>= fun chunk ->
        remaining := remaining_length chunk !remaining;
        (if !remaining = 0L (* End_of_chunk *) then read_line ic
           (* The CRLF at end of chunk *)
         else return (Some ""))
        >>= function
        | Some "" -> return chunk
        | Some _ -> fail ~remaining "no CRLF after chunk data"
        | None -> fail ~remaining "unexpected end of input"
      in
      if !remaining < 0L then fail ~remaining "earlier error"
      else if !remaining = 0L then
        (* Beginning of a chunk: read chunk size, read up to 32K bytes *)
        read_line ic >>= function
        | None -> fail ~remaining "unexpected end of input"
        | Some chunk_size_hex -> (
            match
              Http.Private.Parser.parse_chunk_length (chunk_size_hex ^ "\r\n")
            with
            | Error Partial ->
                assert false
                (* this branch will never be reached here since we feed the full line *)
            | Error (Msg msg) -> fail ~remaining msg
            | Ok (0L, _consumed) ->
                (* TODO: Trailer header support *)
                junk_until_empty_line ~remaining ic
            | Ok (count, _consumed) -> (
                remaining := count;
                read_chunk_fragment () >>= function
                | "" -> fail ~remaining "unexpected end of input"
                | buf -> return (Chunk buf)))
      else
        (* Middle of a chunk, read up to 32K bytes *)
        read_chunk_fragment () >>= function
        | "" -> fail ~remaining "unexpected end of input"
        | buf -> return (Chunk buf)

    let write oc buf =
      let len = String.length buf in
      (* do NOT send empty chunks, as it signals the end of the
         chunked body *)
      if len <> 0 then
        write oc (Printf.sprintf "%x\r\n" len) >>= fun () ->
        write oc buf >>= fun () -> write oc "\r\n"
      else return ()
  end

  module Fixed = struct
    let truncated () = failwith "Unexpected end of fixed-length body"

    let read ~remaining ic () =
      (* TODO functorise string to a bigbuffer *)
      match !remaining with
      | 0L -> return Done
      | -1L -> truncated ()
      | len -> (
          let max_read_len = Int64.of_int 0x8000 in
          let read_len = Int64.to_int (min len max_read_len) in
          read ic read_len >>= function
          | "" ->
              (* Keep reporting the truncation on subsequent reads. *)
              remaining := -1L;
              truncated ()
          | buf ->
              remaining :=
                Int64.sub !remaining (Int64.of_int (String.length buf));
              return
                (match !remaining with 0L -> Final_chunk buf | _ -> Chunk buf))

    (* TODO enforce that the correct length is written? *)
    let write = write
  end

  module Unknown = struct
    (* If we have no idea, then read until EOF (connection shutdown by
       the remote party). *)
    let read ic () =
      read ic 4096 >>= fun buf ->
      if buf = "" then return Done else return (Chunk buf)

    let write = write
  end

  let write_and_flush fn oc buf = fn oc buf >>= fun () -> IO.flush oc

  let make_reader encoding ic =
    let read =
      match encoding with
      | Chunked -> Chunked.read ~remaining:(ref 0L) ic
      | Fixed len -> Fixed.read ~remaining:(ref len) ic
      | Unknown -> Unknown.read ic
    in
    let finished = ref false in
    fun () ->
      if !finished then return Done
      else
        read () >>= fun chunk ->
        if chunk = Done then finished := true;
        return chunk

  let write_ignore_blank writer io s =
    if String.length s = 0 then return () else writer io s

  let make_writer ~flush mode =
    let write =
      match mode with
      | Chunked -> Chunked.write
      | Fixed _ -> Fixed.write
      | Unknown -> Unknown.write
    in
    match flush with
    | false -> write
    | true -> write_and_flush write |> write_ignore_blank

  let read reader = reader ()
  let write writer buf = writer buf
end
