(* Properties of the request parser and of [Http.Header]. *)

open Hegel
open Cohttp_hegel
module Parser = Http.Private.Parser

let show = function
  | Ok (_, n) -> Printf.sprintf "Ok, consumed %d" n
  | Error Parser.Partial -> "Partial"
  | Error (Parser.Msg m) -> "Msg " ^ m

let parses_what_was_rendered tc =
  let r = draw tc ~label:"request" Gen.request in
  let before = draw tc ~label:"before" (binary ~max_size:20 ()) in
  let after = draw tc ~label:"after" (binary ~max_size:20 ()) in
  let head = Wire.render_request_head r in
  let pos = String.length before and len = String.length head in
  let buf = before ^ head ^ after in
  (* The body is left in the buffer, whether or not the window includes it. *)
  List.iter
    (fun len' ->
      match Parser.parse_request ~pos ~len:len' buf with
      | Ok (req, consumed) ->
          Property.same_request tc r req;
          require tc ~msg:"consumed" (consumed = len)
      | e -> failwith (show e))
    [ len; len + String.length after ]

let prefix_is_partial tc =
  let r = draw tc ~label:"request" Gen.request in
  let head = Wire.render_request_head r in
  let len = draw tc ~label:"len" (Gen.range 0 (String.length head - 1)) in
  match Parser.parse_request ~len head with
  | Error Partial -> ()
  | e -> failwith (show e)

(* Bytes from the request grammar in any order, which reach deeper into the
   parser than uniformly random bytes. *)
let soup =
  let atoms =
    [
      "GET"; " "; "/"; "HTTP/1.1"; "HTTP/1."; "\r\n"; "\r"; "\n"; ":"; "\t";
      "Content-Length"; "Transfer-Encoding"; "chunked"; "Content-Range";
      "bytes 0-1/2"; "0"; "9"; "\000"; "\127"; "\255"; "a"; ","; "\r\n\r\n";
    ]
    [@ocamlformat "disable"]
  in
  let atom = one_of [ Gen.choice atoms; binary ~max_size:3 () ] in
  Gen.printed Fun.id (map (String.concat "") (lists atom ~max_size:25 ()))

let total_and_confined (parse : ?pos:int -> ?len:int -> string -> _) equal tc =
  let before = draw tc ~label:"before" (binary ~max_size:5 ()) in
  let s = draw tc ~label:"input" soup in
  let after = draw tc ~label:"after" soup in
  let len = String.length s in
  let alone = parse s in
  let within = parse ~pos:(String.length before) ~len (before ^ s ^ after) in
  Result.iter
    (fun (_, n) -> require tc ~msg:"consumed in range" (n > 0 && n <= len))
    alone;
  require tc ~msg:"bytes outside the window change the result"
    (Result.equal ~ok:(Pair.equal equal Int.equal) ~error:( = ) alone within)

let request_total =
  total_and_confined Parser.parse_request (fun a b ->
      Http.Request.compare a b = 0)

let chunk_total = total_and_confined Parser.parse_chunk_length Int64.equal

let rejects heads tc =
  let after = draw tc ~label:"after" soup in
  Property.for_each tc heads (fun head ->
      match Parser.parse_request (head ^ after) with
      | Error (Msg _) -> ()
      | e -> failwith (show e))

(* chunk-size = 1*HEXDIG, then optional whitespace and extensions. *)
let chunk_size_grammar tc =
  let valid_line =
    Gen.build Fun.id (fun tc ->
        let size = Gen.hex tc (draw_silent tc (Gen.range 0 max_int)) in
        size ^ draw_silent tc Gen.chunk_ext)
  in
  let any_line =
    text ~max_size:10 ~alphabet:"0123456789abcdefABCDEF \t;=x+-_" ()
  in
  let line = draw tc ~label:"line" (one_of [ any_line; valid_line ]) in
  let size, rest = String.cut_first_while Char.Ascii.is_hex_digit line in
  let rest = String.drop_first_while Char.Ascii.is_blank rest in
  let valid = size <> "" && (rest = "" || rest.[0] = ';') in
  match Parser.parse_chunk_length (line ^ "\r\n") with
  | Ok (v, consumed) ->
      require tc ~msg:"accepted an invalid chunk size" valid;
      require tc ~msg:"value" (v = Int64.of_string ("0x" ^ size));
      require tc ~msg:"consumed" (consumed = String.length line + 2)
  | Error Partial -> failwith "Partial for a complete line"
  | Error (Msg m) ->
      (* An implementation may limit the size it accepts. *)
      if valid && String.length size < 15 then
        failwith ("rejected a valid size: " ^ m)

(* [Http.Header] against a list of pairs, oldest first. *)
module Header_model = struct
  type state = {
    mutable h : Http.Header.t;
    mutable model : (string * string) list;
  }

  let same a b = String.lowercase_ascii a = String.lowercase_ascii b
  let name = Gen.choice [ "a"; "A"; "b"; "B"; "Set-Cookie"; "set-cookie" ]
  let value = Gen.choice [ ""; "1"; "2"; "x, y" ]

  let values k m =
    List.filter_map (fun (k', v) -> if same k k' then Some v else None) m

  let without k = List.filter (fun (k', _) -> not (same k k'))
  let rule name step = Stateful.Rule.create ~name ~step ()

  let rules =
    [
      rule "add" (fun tc s ->
          let k = draw tc name and v = draw tc value in
          s.h <- Http.Header.add s.h k v;
          s.model <- s.model @ [ (k, v) ]);
      rule "add_unless_exists" (fun tc s ->
          let k = draw tc name and v = draw tc value in
          s.h <- Http.Header.add_unless_exists s.h k v;
          if values k s.model = [] then s.model <- s.model @ [ (k, v) ]);
      rule "remove" (fun tc s ->
          let k = draw tc name in
          s.h <- Http.Header.remove s.h k;
          s.model <- without k s.model);
      rule "replace" (fun tc s ->
          let k = draw tc name and v = draw tc value in
          s.h <- Http.Header.replace s.h k v;
          (* The order after a replacement is unspecified, so take it. *)
          let got = Http.Header.to_list s.h in
          require tc ~msg:"replace leaves one value" (values k got = [ v ]);
          require tc ~msg:"replace keeps the rest"
            (without k got = without k s.model);
          s.model <- got);
      rule "round trip" (fun _ s ->
          s.h <- Http.Header.of_list (Http.Header.to_list s.h));
    ]

  let invariant name inv = Stateful.Invariant.create ~name ~inv ()

  let invariants =
    [
      invariant "to_list" (fun tc s ->
          require tc (Http.Header.to_list s.h = s.model));
      invariant "lookup" (fun tc s ->
          List.iter
            (fun k ->
              let vs = values k s.model in
              require tc ~msg:"mem" (Http.Header.mem s.h k = (vs <> []));
              require tc ~msg:"get_multi" (Http.Header.get_multi s.h k = vs);
              require tc ~msg:"get is the last value"
                (Http.Header.get s.h k = List.nth_opt (List.rev vs) 0))
            [ "a"; "B"; "set-cookie"; "absent" ]);
    ]
end

let header_model tc =
  Stateful.run tc
    (module Header_model)
    ~init:{ Header_model.h = Http.Header.init (); model = [] }

let () =
  let group name = Property.group ~suite:"http" name in
  Alcotest.run "http properties"
    [
      group "request parser"
        [
          ("parses what was rendered", parses_what_was_rendered);
          ("a strict prefix is partial", prefix_is_partial);
          ("total and confined to its window", request_total);
          ("rejects invalid heads", rejects Gen.invalid_heads);
        ];
      group "chunk size"
        [
          ("total and confined to its window", chunk_total);
          ("accepts only the grammar", chunk_size_grammar);
        ];
      group "header" [ ("agrees with a list of pairs", header_model) ];
    ]
