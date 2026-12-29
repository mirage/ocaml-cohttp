(*{{{ Copyright (c) 2012-2013 Anil Madhavapeddy <anil@recoil.org>
 * Copyright (c) 2011-2012 Martin Jambon <martin@mjambon.com>
 * Copyright (c) 2010 Mika Illouz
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

let trim_whitespace = Http.Header.Private.trim_whitespace

let split_header str =
  match Stringext.split ~max:2 ~on:':' str with
  | [ x; y ] -> [ x; trim_whitespace y ]
  | x -> x

(* The total size of the header lines, including each CRLF and the empty line.
   [IO.read_line] only limits the size of one line. *)
let max_header_size = 16 * 1024

module Make (IO : S.IO) = struct
  open IO
  module Transfer_IO = Transfer_io.Make (IO)

  let add_field headers = function
    | None -> headers
    | Some (name, [ value ]) -> Header.add headers name value
    | Some (name, parts) ->
        Header.add headers name
          (trim_whitespace (String.concat " " (List.rev parts)))

  let rec parse_headers ic remaining headers pending =
    read_line ic >>= function
    | Some line when String.length line + 2 > remaining ->
        return (Error (headers, "Response header too large"))
    | Some "" -> return (Ok (add_field headers pending))
    | None ->
        (* The end of input, or a line that does not end in CRLF. *)
        return
          (Error (add_field headers pending, "Invalid or missing header line"))
    | Some line -> (
        let remaining = remaining - String.length line - 2 in
        (* RFC 9112 section 5.2: unfold response fields before interpreting them. *)
        if line.[0] = ' ' || line.[0] = '\t' then
          match pending with
          | None -> return (Error (headers, "Unexpected header continuation"))
          | Some (name, parts) ->
              parse_headers ic remaining headers
                (Some (name, trim_whitespace line :: parts))
        else
          let headers = add_field headers pending in
          match split_header line with
          | [ name; value ] ->
              parse_headers ic remaining headers (Some (name, [ value ]))
          | _ -> return (Error (headers, "Malformed header line: " ^ line)))

  let parse ic =
    parse_headers ic max_int (Header.init ()) None >>= function
    | Ok headers | Error (headers, _) -> return headers

  let read ic =
    parse_headers ic max_header_size (Header.init ()) None >>= function
    | Ok headers -> return (`Ok headers)
    | Error (_, msg) -> return (`Invalid msg)

  let write headers oc = IO.write oc (Header.to_string headers)
end
