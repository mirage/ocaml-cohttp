(* Registers properties with Alcotest, and compares messages with the model. *)

(* Applies [f] to every element, for lists too short to sample from. *)
let for_each tc xs f =
  List.iter
    (fun x ->
      try f x
      with e ->
        Hegel.note tc (Printf.sprintf "for %S" x);
        raise e)
    xs

let same tc what expected got =
  if expected <> got then (
    Hegel.note tc (Printf.sprintf "%s: expected %S" what expected);
    Hegel.note tc (Printf.sprintf "%s: got      %S" what got);
    failwith what)

let same_fields tc expected headers =
  same tc "fields"
    (Wire.show_pairs (Wire.pairs expected))
    (Wire.show_pairs (Http.Header.to_list headers))

let same_request tc (r : Wire.request) (req : Http.Request.t) =
  same tc "method" r.meth (Http.Method.to_string req.meth);
  same tc "target" r.target req.resource;
  same tc "version"
    (Printf.sprintf "HTTP/1.%d" r.minor)
    (Http.Version.to_string req.version);
  same_fields tc (Wire.all_fields r) req.headers

let same_response tc (r : Wire.response) (res : Http.Response.t) =
  Hegel.require tc ~msg:"status" (Http.Status.to_int res.status = r.status);
  same_fields tc (Wire.all_rfields r) res.headers

(* An Alcotest group. [suite] identifies the failures that Hegel stores. *)
let group ~suite ?(setup = ignore) name tests =
  let case (title, f) =
    Alcotest.test_case title `Quick (fun () ->
        setup ();
        Hegel.run_hegel_test ~database_key:(suite ^ ": " ^ title) f)
  in
  (name, List.map case tests)
