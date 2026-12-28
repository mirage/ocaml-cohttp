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

(** HTTP/1.1 request handling *)

include S.Request with type t = Http.Request.t
(** This contains the metadata for a HTTP/1.x request header, including the
    {!field-headers}, {!field-version}, {!field-meth} and {!field-uri}. The body
    is handled by the separate {!S} module type, as it is dependent on the IO
    implementation.

    The interface exposes a [fieldslib] interface which provides individual
    accessor functions for each of the records below. It also provides [sexp]
    serializers to convert to-and-from an {!Core.Std.Sexp.t}. *)

val has_body : t -> [ `No | `Unknown | `Yes ]

val pp_hum : Format.formatter -> t -> unit
(** Human-readable output, used by the toplevel printer *)

module Make (IO : S.IO) : S.Http_io with type t = t and module IO = IO
[@@deprecated "This functor is not part of the public API."]

module Private : sig
  val expects_continue : t -> bool
  (** Whether the server should send [100 Continue] before reading the body. *)

  val max_unread_body : int
  (** The servers skip a request body that the handler has not read, so that the
      next request can follow. They close the connection instead if there is
      more than this left. The value is that of Go's HTTP server. *)

  module Make (IO : S.IO) : S.Http_io with type t = t and module IO = IO
end
