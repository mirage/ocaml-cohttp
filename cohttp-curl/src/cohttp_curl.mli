module Private : sig
  module Error : sig
    type t

    val create : Curl.curlCode -> t
    val message : t -> string
    val is_timeout : t -> bool
  end

  module Sink : sig
    type 'a t

    val string : string t
    (** Buffer up to 64 MiB of response data. *)

    val string_with_limit : max_bytes:int -> string t
    (** Limit the buffered body to [max_bytes]. Larger bodies fail with a curl
        write error. The response headers remain available.
        @raise Invalid_argument for limits outside [0..Sys.max_string_length].
    *)

    val discard : unit t
  end

  module Source : sig
    type t

    val empty : t
    val string : string -> t
  end

  module Request : sig
    type 'a t

    val curl : _ t -> Curl.t

    val body : 'a t -> 'a
    (** [body t] this must be called after curl completes the requests. it can
        only be called once *)

    val create :
      ?timeout_ms:int ->
      ?headers:Http.Header.t ->
      Http.Method.t ->
      uri:string ->
      input:Source.t ->
      output:'a Sink.t ->
      on_response:(Http.Response.t -> unit) ->
      'a t
  end
end
