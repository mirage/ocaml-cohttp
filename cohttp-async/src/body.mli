open! Base
open! Async_kernel

type t = [ Cohttp.Body.t | `Pipe of string Pipe.Reader.t ] [@@deriving sexp_of]

include Cohttp.S.Body with type t := t

val to_string : t -> string Deferred.t
val to_string_list : t -> string list Deferred.t
val to_pipe : t -> string Pipe.Reader.t
val of_pipe : string Pipe.Reader.t -> t
val map : t -> f:(string -> string) -> t
val as_pipe : t -> f:(string Pipe.Reader.t -> string Pipe.Reader.t) -> t
val to_form : t -> (string * string list) list Deferred.t
val is_empty : t -> [ `True | `False | `Unknown ]

module Private : sig
  val write_body :
    ('a -> string -> unit Deferred.t) -> t -> 'a -> unit Deferred.t

  val pipe_of_body :
    ('a -> Cohttp.Transfer.chunk Deferred.t) -> 'a -> string Pipe.Reader.t

  val pipe_of_body_until_closed :
    ('a -> Cohttp.Transfer.chunk Deferred.t) -> 'a -> string Pipe.Reader.t
  (** Stop reading when the consumer closes the pipe. Use only on a connection
      that will be closed with the pipe. *)

  val pipe_of_body_with_finished :
    ?max_skip:int ->
    ('a -> Cohttp.Transfer.chunk Deferred.t) ->
    'a ->
    string Pipe.Reader.t * bool Deferred.t
  (** [pipe_of_body_with_finished read_chunk ic] is [pipe_of_body read_chunk ic]
      paired with a deferred that becomes [true] once the whole body has been
      read from [ic], even if the pipe was closed earlier. It becomes [false],
      and nothing more is read, if the body goes on for more than [max_skip]
      bytes after the pipe was closed. There is no limit by default. *)

  val disable_chunked_encoding : t -> (t * int64) Deferred.t
  val drain : t -> unit Deferred.t
end
