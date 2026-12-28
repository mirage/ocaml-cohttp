open Lwt
open OUnit
open Cohttp_lwt_unix

type 'a io = 'a Lwt.t
type ic = Cohttp_lwt_unix.Private.Input_channel.t
type oc = Lwt_io.output_channel
type body = Cohttp_lwt.Body.t

type response_action =
  [ `Expert of Http.Response.t * (ic -> oc -> unit io)
  | `Response of Http.Response.t * body ]

type spec = Request.t -> body -> response_action io
type async_test = unit -> unit Lwt.t

let response rsp = `Response rsp

let expert ?(rsp = Http.Response.make ()) f _req _body =
  return (`Expert (rsp, f))

let const rsp _req _body = rsp >|= response
let response_sequence = Cohttp_test.response_sequence failwith
let () = Debug.activate_debug ()
let () = Logs.set_level (Some Info)

let temp_server spec callback =
  let socket = Lwt_unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Lwt_unix.bind socket (Unix.ADDR_INET (Unix.inet_addr_any, 0)) >>= fun () ->
  Lwt_unix.listen socket 40;
  let port =
    match Lwt_unix.getsockname socket with
    | Unix.ADDR_INET (_, port) -> port
    | Unix.ADDR_UNIX _ -> assert false
  in
  let server =
    Server.make_response_action ~callback:(fun _ req body -> spec req body) ()
  in
  let uri = Uri.of_string ("http://localhost:" ^ string_of_int port) in
  let server_failed, server_failed_wake = Lwt.task () in
  let server =
    Lwt.catch
      (fun () -> Server.create ~mode:(`TCP (`Socket socket)) server)
      (function
        | Lwt.Canceled -> Lwt.return_unit
        | exn ->
            Lwt.wakeup_exn server_failed_wake exn;
            Lwt.reraise exn)
  in
  (* This is for all the tests of a suite, on a CI machine that may be busy. *)
  Lwt.pick [ Lwt_unix.with_timeout 60. (fun () -> callback uri); server_failed ]
  >|= fun res ->
  Lwt.cancel server;
  res

let test_server_s ?(name = "Cohttp Server Test") spec f =
  temp_server spec (fun uri ->
      Logs.info (fun f -> f "Test %s running on %s" name (Uri.to_string uri));
      let tests = f uri in
      let results =
        tests
        |> Lwt_list.map_s (fun (name, test) ->
            Logs.info (fun f -> f "Running %s" name);
            let res =
              Lwt.try_bind test
                (fun () -> return `Ok)
                (fun exn -> return (`Exn exn))
            in
            res >|= fun res -> (name, res))
      in
      results >|= fun results ->
      let ounit_tests =
        results
        |> List.map (fun (name, res) ->
            name >:: fun () -> match res with `Ok -> () | `Exn x -> raise x)
      in
      name >::: ounit_tests)

let run_async_tests test = test >|= OUnit.run_test_tt_main
