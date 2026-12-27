open Base
open Async_kernel
module B = Cohttp.Body

type t = [ B.t | `Pipe of string Pipe.Reader.t ] [@@deriving sexp_of]

let empty = `Empty
let of_string s = (B.of_string s :> t)
let of_pipe p = `Pipe p

let to_string = function
  | #B.t as body -> return (B.to_string body)
  | `Pipe s -> Pipe.to_list s >>| String.concat

let to_string_list = function
  | #B.t as body -> return (B.to_string_list body)
  | `Pipe s -> Pipe.to_list s

let drain = function #B.t -> return () | `Pipe p -> Pipe.drain p

let is_empty (body : t) =
  match body with
  | #B.t as body -> if B.is_empty body then `True else `False
  | `Pipe _ -> `Unknown

let to_pipe = function
  | `Empty -> Pipe.of_list []
  | `String s -> Pipe.singleton s
  | `Strings sl -> Pipe.of_list sl
  | `Pipe p -> p

let disable_chunked_encoding = function
  | #B.t as body -> return (body, B.length body)
  | `Pipe s ->
      Pipe.to_list s >>| fun l ->
      let body = `Strings l in
      let len = B.length body in
      (body, len)

let transfer_encoding = function
  | #B.t as t -> B.transfer_encoding t
  | `Pipe _ -> Cohttp.Transfer.Chunked

let of_string_list strings = `Strings strings

let map t ~f =
  match t with
  | #B.t as t -> (B.map f t :> t)
  | `Pipe p -> `Pipe (Pipe.map p ~f)

let as_pipe t ~f = `Pipe (t |> to_pipe |> f)
let to_form t = to_string t >>| Uri.query_of_encoded
let of_form ?scheme f = Uri.encoded_of_query ?scheme f |> of_string

let write_body write_body (body : t) writer =
  match body with
  | `Empty -> return ()
  | `String s -> write_body writer s
  | `Strings sl -> Deferred.List.iter ~how:`Sequential sl ~f:(write_body writer)
  | `Pipe p -> Pipe.iter p ~f:(write_body writer)

(* Once the consumer has closed the pipe, up to [max_skip] bytes are read and
   ignored. The result is whether the end of the body was reached. *)
let transfer ~max_skip read_chunk ic writer =
  Deferred.repeat_until_finished max_skip (fun left ->
      if left < 0 && Pipe.is_closed writer then return (`Finished false)
      else
        read_chunk ic >>= function
        | Cohttp.Transfer.Chunk buf -> (
            Pipe.write_when_ready writer ~f:(fun write -> write buf)
            >>| function
            | `Ok () -> `Repeat left
            | `Closed -> `Repeat (left - String.length buf))
        | Final_chunk buf ->
            Pipe.write_when_ready writer ~f:(fun write -> write buf)
            >>| fun _ -> `Finished true
        | Done -> return (`Finished true))

let pipe_of_body read_chunk ic =
  (* Keep-alive connections must drain the body before the next message. *)
  Pipe.create_reader ~close_on_exception:false (fun writer ->
      transfer ~max_skip:Int.max_value read_chunk ic writer >>| ignore)

let pipe_of_body_until_closed read_chunk ic =
  Pipe.create_reader ~close_on_exception:true (fun writer ->
      (* Closing a one-shot response closes the socket, which can interrupt a
         read already in progress. Propagate errors while the pipe is open. *)
      Monitor.try_with (fun () -> transfer ~max_skip:(-1) read_chunk ic writer)
      >>| function
      | Ok (_ : bool) -> ()
      | Error _ when Pipe.is_closed writer -> ()
      | Error exn -> raise exn)

let pipe_of_body_with_finished ?(max_skip = Int.max_value) read_chunk ic =
  let finished = Ivar.create () in
  let read_chunk ic =
    read_chunk ic >>| fun chunk ->
    (match chunk with
    | Cohttp.Transfer.Chunk _ -> ()
    | Final_chunk _ | Done -> Ivar.fill_if_empty finished true);
    chunk
  in
  let pipe =
    Pipe.create_reader ~close_on_exception:false (fun writer ->
        transfer ~max_skip read_chunk ic writer >>| Ivar.fill_if_empty finished)
  in
  (pipe, Ivar.read finished)

module Private = struct
  let write_body = write_body
  let pipe_of_body = pipe_of_body
  let pipe_of_body_until_closed = pipe_of_body_until_closed
  let pipe_of_body_with_finished = pipe_of_body_with_finished
  let disable_chunked_encoding = disable_chunked_encoding
  let drain = drain
end
