(* The other end of a connection to a backend, on blocking sockets. It reads
   messages with its own small parser, so that a mistake in cohttp cannot hide
   itself. *)

exception Closed

(* Long enough for a loaded machine. Only a backend that hangs waits for it.
   After that the test has failed, so a short timeout lets Hegel look for a
   smaller example in reasonable time. *)
let initial_timeout = 5.0
let timeout = ref initial_timeout
let setup () = timeout := initial_timeout

let timed_out () =
  timeout := 0.2;
  failwith "timed out waiting for the backend"

type t = { fd : Unix.file_descr; mutable pending : string }

let make fd =
  Unix.setsockopt_float fd SO_RCVTIMEO !timeout;
  Unix.setsockopt_float fd SO_SNDTIMEO !timeout;
  { fd; pending = "" }

let accept fd =
  match Unix.select [ fd ] [] [] !timeout with
  | [], _, _ -> timed_out ()
  | _ -> make (fst (Unix.accept ~cloexec:true fd))

let close t = try Unix.close t.fd with Unix.Unix_error _ -> ()

let refill t =
  let b = Bytes.create 65536 in
  match Unix.read t.fd b 0 (Bytes.length b) with
  | 0 | (exception Unix.Unix_error ((ECONNRESET | EPIPE), _, _)) -> raise Closed
  | n -> t.pending <- t.pending ^ Bytes.sub_string b 0 n
  | exception Unix.Unix_error ((EAGAIN | EWOULDBLOCK), _, _) -> timed_out ()

let rec take t n =
  if String.length t.pending < n then (
    refill t;
    take t n)
  else
    let s, rest = String.cut_first n t.pending in
    t.pending <- rest;
    s

let rec line t =
  match String.split_first ~sep:"\r\n" t.pending with
  | Some (l, rest) ->
      t.pending <- rest;
      l
  | None ->
      refill t;
      line t

let rec to_close t =
  match refill t with
  | () -> to_close t
  | exception Closed ->
      let s = t.pending in
      t.pending <- "";
      s

let expect_closed t =
  match to_close t with
  | "" -> ()
  | s -> failwith (Printf.sprintf "unexpected data %S" s)

type message = {
  start : string list;  (** The words of the start line. *)
  fields : (string * string) list;  (** Names in lowercase. *)
  content : string;
}

let get m name = List.assoc_opt name m.fields

let expect_status status m =
  match m.start with
  | _ :: s :: _ when s = status -> ()
  | l -> failwith ("status line: " ^ String.concat " " l)

let rec read_fields t =
  match line t with
  | "" -> []
  | l ->
      let name, value = Option.get (String.split_first ~sep:":" l) in
      (String.lowercase_ascii name, String.trim value) :: read_fields t

let rec read_chunks t =
  match int_of_string ("0x" ^ line t) with
  | 0 ->
      ignore (read_fields t);
      ""
  | n ->
      let s = take t n in
      if take t 2 <> "\r\n" then failwith "no CRLF after chunk";
      s ^ read_chunks t

let read_head t =
  let start = String.split_on_char ' ' (line t) in
  { start; fields = read_fields t; content = "" }

let read_content t m =
  match (get m "transfer-encoding", get m "content-length") with
  | Some "chunked", None -> { m with content = read_chunks t }
  | None, Some n -> { m with content = take t (int_of_string n) }
  | None, None -> m
  | _ -> failwith "unexpected framing"

let read_message t = read_content t (read_head t)

(* Writes each segment on its own, with a pause so that the backend usually
   reads them separately. The backend may close the connection first. *)
let send t segments =
  try
    List.iter
      (fun s ->
        let n = String.length s in
        if Unix.write_substring t.fd s 0 n < n then timed_out ();
        Unix.sleepf 5e-5)
      segments
  with Unix.Unix_error ((EPIPE | ECONNRESET), _, _) -> ()

let finish_sending t =
  try Unix.shutdown t.fd SHUTDOWN_SEND with Unix.Unix_error _ -> ()

(* Runs [f] while another thread runs [g], and raises what either raises. *)
let while_running g f =
  let error = ref None in
  let th = Thread.create (fun () -> try g () with e -> error := Some e) () in
  let r = Fun.protect ~finally:(fun () -> Thread.join th) f in
  Option.iter raise !error;
  r

(* A write to a closed connection fails with EPIPE instead. *)
let () = Sys.set_signal Sys.sigpipe Sys.Signal_ignore
