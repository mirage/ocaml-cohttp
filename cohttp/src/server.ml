module type S = sig
  module IO : S.IO

  type body
  type conn = IO.conn * Connection.t
  type response

  type response_action =
    [ `Expert of Http.Response.t * (IO.ic -> IO.oc -> unit IO.t)
    | `Response of response ]
  (** A request handler can respond in two ways:

      - Using [`Response], with a {!Response.t} and a {!body}.
      - Using [`Expert], with a {!Response.t} and an IO function that is
        expected to write the response body. The IO function has access to the
        underlying {!IO.ic} and {!IO.oc}, which allows writing a response body
        more efficiently, stream a response or to switch protocols entirely
        (e.g. websockets). After the [unit IO.t] is resolved, the next request
        of the connection is processed, unless {!Http.Request.is_keep_alive} or
        {!Http.Response.is_keep_alive} is [false], or too much of the request
        body was left unread. To close the connection, give the response a
        [Connection: close] header. Closing the {!IO.ic} is not enough: a
        request that is already in the buffer is still served. *)

  type t

  val make_response_action :
    ?conn_closed:(conn -> unit) ->
    callback:(conn -> Http.Request.t -> body -> response_action IO.t) ->
    unit ->
    t
  (** [make_response_action ?conn_closed ~callback ()] is a server that calls
      [callback] for each request, and [conn_closed] when a connection ends,
      whether the client or the server closes it, or after an error. *)

  val make_expert :
    ?conn_closed:(conn -> unit) ->
    callback:
      (conn ->
      Http.Request.t ->
      body ->
      (Http.Response.t * (IO.ic -> IO.oc -> unit IO.t)) IO.t) ->
    unit ->
    t

  val make :
    ?conn_closed:(conn -> unit) ->
    callback:(conn -> Http.Request.t -> body -> response IO.t) ->
    unit ->
    t
  (** [make ~callback ()] is a server that calls [callback] for each request. Of
      the transfer codings, only [chunked] is removed from the body: see
      {!Http.Transfer} for requests that use others, such as [gzip]. *)

  val respond :
    ?headers:Http.Header.t ->
    status:Http.Status.t ->
    body:body ->
    unit ->
    response IO.t
  (** [respond ?headers ~status ~body] will respond to an HTTP request with the
      given [status] code and response [body]. The transfer encoding will be
      detected from the [body] value and set to chunked encoding if it cannot be
      determined immediately. You can override the encoding by supplying an
      appropriate [Content-length] or [Transfer-encoding] in the [headers]
      parameter. *)

  val respond_string :
    ?headers:Http.Header.t ->
    status:Http.Status.t ->
    body:string ->
    unit ->
    response IO.t

  val callback : t -> IO.conn -> IO.ic -> IO.oc -> unit IO.t
end
