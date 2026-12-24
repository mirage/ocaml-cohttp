(*{{{ Copyright (c) 2012-2013 Anil Madhavapeddy <anil@recoil.org>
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

val max_header_size : int
(** Maximum size of a response head in bytes, including the status line and all
    CRLFs. *)

module Make (IO : S.IO) : sig
  val parse : IO.ic -> Header.t IO.t
  (** [parse ic] reads header lines up to an empty line or the end of input. It
      unfolds continuation lines into the preceding field value. It stops at a
      malformed field, leaving the rest of the input unread. *)

  val read : IO.ic -> [ `Ok of Header.t | `Invalid of string ] IO.t
  (** [read ic] is like {!parse} but returns [`Invalid reason] for a malformed
      field or if the headers exceed {!max_header_size} bytes. *)

  val read_with_limit :
    max_bytes:int -> IO.ic -> [ `Ok of Header.t | `Invalid of string ] IO.t
  (** Like {!read}, with a byte budget for the remaining header lines and their
      terminating empty line. *)

  val write : Header.t -> IO.oc -> unit IO.t
end
