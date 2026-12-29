type ('address, 'listening_on) t
  constraint 'address = [< Async_unix.Socket.Address.t ]
[@@deriving sexp_of]

val close : (_, _) t -> unit Async_kernel.Deferred.t
val close_finished : (_, _) t -> unit Async_kernel.Deferred.t
val is_closed : (_, _) t -> bool
val listening_on : (_, 'listening_on) t -> 'listening_on
val num_connections : (_, _) t -> int

type response = Http.Response.t * Body.t [@@deriving sexp_of]

type 'r respond_t =
  ?headers:Http.Header.t ->
  ?body:Body.t ->
  Http.Status.t ->
  'r Async_kernel.Deferred.t

type response_action =
  [ `Expert of
    Http.Response.t
    * (Async_unix.Reader.t ->
      Async_unix.Writer.t ->
      unit Async_kernel.Deferred.t)
  | `Response of response ]
(** A request handler can respond in two ways:

    - Using [`Response], with a {!Http.Response.t} and a {!Body.t}.
    - Using [`Expert], with a {!Http.Response.t} and an IO function that is
      expected to write the response body. The IO function has access to the
      underlying {!Async_unix.Reader.t} and {!Async_unix.Writer.t}, which allows
      writing a response body more efficiently, stream a response or to switch
      protocols entirely (e.g. websockets). What the handler has not read of the
      request body is skipped before the response, up to 256 KiB. If more is
      left, the {!Async_unix.Reader.t} starts with it. The handler has to read
      the {!Body.t} before it returns: it is empty afterwards. The IO function
      has to close the {!Async_unix.Reader.t}. The connection is closed once the
      [unit Async_kernel.Deferred.t] is resolved. *)

val respond : response respond_t

val resolve_local_file : docroot:string -> uri:Uri.t -> string
[@@deprecated "Please use Cohttp.Path.resolve_local_file. "]
(** Resolve a URI and a docroot into a concrete local filename. *)

val respond_with_pipe :
  ?headers:Http.Header.t ->
  ?code:Http.Status.t ->
  string Async_kernel.Pipe.Reader.t ->
  response Async_kernel.Deferred.t
(** Respond with a [string] Pipe that provides the response string
    Pipe.Reader.t.

    @param code Default is HTTP 200 `OK *)

val respond_string :
  ?headers:Http.Header.t ->
  ?status:Http.Status.t ->
  string ->
  response Async_kernel.Deferred.t

val respond_with_redirect :
  ?headers:Http.Header.t -> Uri.t -> response Async_kernel.Deferred.t
(** Respond with a redirect to an absolute [uri]

    @param uri Absolute URI to redirect the client to *)

val respond_with_file :
  ?headers:Http.Header.t ->
  ?error_body:string ->
  string ->
  response Async_kernel.Deferred.t
(** Respond with file contents, and [error_string Pipe.Async_unix.Reader.t] if
    the file isn't found *)

type mode = Conduit_async.server

val create_expert :
  ?max_connections:int ->
  ?backlog:int ->
  ?buffer_age_limit:Async_unix.Writer.buffer_age_limit ->
  ?mode:mode ->
  on_handler_error:[ `Call of 'address -> exn -> unit | `Ignore | `Raise ] ->
  ('address, 'listening_on) Async.Tcp.Where_to_listen.t ->
  (body:Body.t ->
  'address ->
  Http.Request.t ->
  response_action Async_kernel.Deferred.t) ->
  ('address, 'listening_on) t Async_kernel.Deferred.t
(** Build a HTTP server and expose the [IO.ic] and [IO.oc]s, based on the
    [Tcp.Server] interface. See {!create} for an invalid body. *)

val create :
  ?max_connections:int ->
  ?backlog:int ->
  ?buffer_age_limit:Async_unix.Writer.buffer_age_limit ->
  ?mode:Conduit_async.server ->
  on_handler_error:[ `Call of 'address -> exn -> unit | `Ignore | `Raise ] ->
  ('address, 'listening_on) Async.Tcp.Where_to_listen.t ->
  (body:Body.t ->
  'address ->
  Http.Request.t ->
  response Async_kernel.Deferred.t) ->
  ('address, 'listening_on) t Async_kernel.Deferred.t
(** Build a HTTP server, based on the [Tcp.Server] interface.

    Of the transfer codings, only [chunked] is removed from the request body:
    see {!Http.Transfer} for requests that use others, such as [gzip].

    If a request body is invalid, or if the client leaves before its end, the
    server closes the connection, and [on_handler_error] is not called. It does
    not close the pipe of the body: a handler that waits for the rest is never
    resumed, and so does not release what it holds. The error, and what the
    handler raises afterwards, are logged by the source [cohttp.async.server].
*)

module Expert : sig
  val create :
    (body:Body.t -> 'addr -> Http.Request.t -> response Async_kernel.Deferred.t) ->
    'addr ->
    Async_unix.Reader.t ->
    Async_unix.Writer.t ->
    unit Async_kernel.Deferred.t
  (** [create] accepts a user provided cohttp handler, and creates a server
      callback that works with user provided socket address,
      [Async_unix.Reader.t] and [Async_unix.Writer.t]. This can be useful if
      there is a need for more control over how the Reader and Writer get
      created. The caller closes them once the callback is resolved. After an
      invalid request body, the handler may still run at this point. *)

  val create_with_response_action :
    (body:Body.t ->
    'addr ->
    Http.Request.t ->
    response_action Async_kernel.Deferred.t) ->
    'addr ->
    Async_unix.Reader.t ->
    Async_unix.Writer.t ->
    unit Async_kernel.Deferred.t
  (** [create_with_response_action] is similar to [create] but the user provided
      handler can use [Cohttp_async.Server.response_action], and has access to
      using the Expert mode response that can access the underlying
      reader/writer pair from within the http handler. *)
end
