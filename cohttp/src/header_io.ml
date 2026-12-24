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

let split_header str =
  match Stringext.split ~max:2 ~on:':' str with
  | [ x; y ] -> [ x; String.trim y ]
  | x -> x

let max_header_size = 16 * 1024

module Make (IO : S.IO) = struct
  open IO
  module Transfer_IO = Transfer_io.Make (IO)

  let rec parse_headers ic remaining headers =
    read_line ic >>= function
    | None -> return (Ok headers)
    | Some line when String.length line + 2 > remaining ->
        return (Error (headers, "Response header too large"))
    | Some "" -> return (Ok headers)
    | Some line -> (
        match split_header line with
        | [ hd; tl ] ->
            parse_headers ic
              (remaining - String.length line - 2)
              (Header.add headers hd tl)
        | _ -> return (Error (headers, "Malformed header line: " ^ line)))

  let parse ic =
    parse_headers ic max_int (Header.init ()) >>= function
    | Ok headers | Error (headers, _) -> return headers

  let read_with_limit ~max_bytes ic =
    parse_headers ic max_bytes (Header.init ()) >>= function
    | Ok headers -> return (`Ok headers)
    | Error (_, msg) -> return (`Invalid msg)

  let read ic = read_with_limit ~max_bytes:max_header_size ic
  let write headers oc = IO.write oc (Header.to_string headers)
end
