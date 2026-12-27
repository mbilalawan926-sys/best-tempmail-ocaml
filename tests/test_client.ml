(* Needs tests/mock_server.py running: python3 tests/mock_server.py 8765 &   then: dune test *)
module B = Best_tempmail

let mock = Option.value ~default:"http://127.0.0.1:8765" (Sys.getenv_opt "BTM_MOCK_URL")
let addr = "nepu+signup@linsal.site"
let key = "test-key-0000"

(* The mock is driven through the library's own plain HTTP layer. *)
let ctl = B.create ~base_url:mock ()

let reset routes =
  ignore (B.request ctl "POST" "/__mock/reset" ~body:(`Assoc [ ("routes", `List routes) ]) ())

let requests () =
  match Yojson.Safe.from_string (fst (B.request ctl "GET" "/__mock/requests" ())) with `List l -> l | _ -> []

let field k = function `Assoc l -> (try List.assoc k l with Not_found -> `Null) | _ -> `Null
let s k j = match field k j with `String x -> x | _ -> ""
let path_ends_wait r = Filename.check_suffix (s "path" r) "/wait"
let waited () = List.length (List.filter path_ends_wait (requests ()))

let route m suffix rs = `Assoc [ ("method", `String m); ("path_suffix", `String suffix); ("responses", `List rs) ]
let hdrs h = `Assoc (List.map (fun (k, v) -> (k, `String v)) h)
let js ?(h = []) st b = `Assoc [ ("status", `Int st); ("json", b); ("headers", hdrs h) ]
let txt ?(h = []) st t = `Assoc [ ("status", `Int st); ("text", `String t); ("headers", hdrs h) ]

let summary =
  `Assoc
    [ ("id", `String "m1"); ("from", `String "Shop <no@shop.com>"); ("subject", `String "Your code");
      ("date", `String "2026-12-27T10:00:00.000Z"); ("has_attachments", `Bool false); ("to", `String addr) ]

let listing ms =
  js 200
    (`Assoc [ ("messages", `List ms); ("has_more", `Bool false); ("scanned", `Int (List.length ms));
              ("scan_limit_reached", `Bool false) ])

let c = B.create ~api_key:key ~base_url:(mock ^ "/v1") ()

(* -------------------------------------------------------------- runner *)
let failures = ref 0

let test name f =
  match f () with
  | () -> print_endline ("  ok    " ^ name)
  | exception e ->
      incr failures;
      Printf.printf "  FAIL  %s\n        %s\n%!" name (Printexc.to_string e)

let eq ?(what = "value") a b = if a <> b then failwith (Printf.sprintf "%s: expected %S, got %S" what b a)
let check ok what = if not ok then failwith what

let raises name pred f =
  match f () with
  | _ -> failwith ("expected " ^ name ^ ", nothing was raised")
  | exception e when pred e -> e
  | exception e -> failwith ("expected " ^ name ^ ", got " ^ Printexc.to_string e)

let is_api = function B.Api_error _ -> true | _ -> false
let is_sig = function B.Invalid_signature _ -> true | _ -> false
let is_invalid = function Invalid_argument _ -> true | _ -> false

let refuse ms =
  reset
    [ route "GET" "/wait" [ txt 500 "this mock refuses the long poll" ];
      route "GET" "/otp" [ js 200 (`Assoc [ ("message_id", `String "m1"); ("code", `String "482913"); ("confidence", `String "high") ]) ];
      route "GET" "/messages" [ listing ms ] ]

(* Without the mock (an opam --with-test build, say) the suite skips, unless
   BTM_REQUIRE_MOCK is set, as CI does. *)
let () =
  match B.request ctl "GET" "/__mock/requests" () with
  | _ -> ()
  | exception B.Transport_error _ when Sys.getenv_opt "BTM_REQUIRE_MOCK" = None ->
      print_endline "skipped: start it with python3 tests/mock_server.py 8765";
      exit 0

let () =
  test "create_inbox sends no body when nothing is set, only set fields otherwise" (fun () ->
      reset [ route "POST" "/inboxes" [ js 201 (`Assoc [ ("address", `String "a@b.site") ]) ] ];
      eq (B.create_inbox c).address "a@b.site";
      ignore (B.create_inbox ~domain:"linsal.site" ~lifetime_minutes:60 c);
      match requests () with
      | r1 :: r2 :: _ ->
          eq ~what:"first body" (s "body" r1) "";
          check
            (Yojson.Safe.from_string (s "body" r2)
            = `Assoc [ ("domain", `String "linsal.site"); ("lifetime_minutes", `Int 60) ])
            "second body"
      | _ -> failwith "expected two requests");

  test "plus-addressed address survives the path" (fun () ->
      reset [ route "GET" "" [ js 200 (`Assoc [ ("address", `String addr) ]) ] ];
      ignore (B.get_inbox c addr);
      eq (s "raw_path" (List.hd (requests ()))) "/v1/inboxes/nepu%2Bsignup%40linsal.site");

  test "delete: 404 is success, 500 is not" (fun () ->
      reset [ route "DELETE" "" [ js 404 (`Assoc [ ("error", `String "gone") ]) ] ];
      B.delete_inbox c addr;
      reset [ route "DELETE" "" [ js 500 (`Assoc [ ("error", `String "boom") ]) ] ];
      ignore (raises "Api_error" is_api (fun () -> B.delete_inbox c addr)));

  test "list sends every filter and nothing else" (fun () ->
      reset [ route "GET" "/messages" [ listing [] ] ];
      ignore
        (B.list_messages c addr
           ~options:
             [ `Until "2026-12-28T00:00:00Z"; `Limit 20; `Offset 40; `Order `Oldest; `From "github";
               `Subject "verify"; `Q "confirm"; `To "+signup"; `Body "click"; `Exclude_from "news";
               `Exclude_subject "welcome"; `Attachment_name "invoice"; `Attachment_type "pdf";
               `Has_attachments false; `Has_code true; `Has_link false; `Since "2026-12-27T10:00:00Z" ]);
      let want =
        [ ("limit", "20"); ("offset", "40"); ("order", "oldest"); ("from", "github"); ("subject", "verify");
          ("q", "confirm"); ("to", "+signup"); ("body", "click"); ("exclude_from", "news");
          ("exclude_subject", "welcome"); ("attachment_name", "invoice"); ("attachment_type", "pdf");
          ("has_attachments", "false"); ("has_code", "true"); ("has_link", "false");
          ("since", "2026-12-27T10:00:00Z"); ("until", "2026-12-28T00:00:00Z") ]
      in
      let got =
        match field "query" (List.hd (requests ())) with
        | `Assoc l -> List.map (fun (k, v) -> (k, match v with `String x -> x | _ -> "?")) l
        | _ -> []
      in
      check (List.sort compare got = List.sort compare want) "query";
      ignore (raises "Invalid_argument" is_invalid (fun () -> B.list_messages c addr ~options:[ `Limit 0 ]));
      ignore (raises "Invalid_argument" is_invalid (fun () -> B.list_messages c addr ~options:[ `Offset (-1) ])));

  test "get_message reads the nested message and attachment shape" (fun () ->
      reset
        [ route "GET" "/m1"
            [ js 200
                (`Assoc
                  [ ("success", `Bool true);
                    ( "message",
                      `Assoc
                        [ ("id", `String "m1"); ("text", `String "hi");
                          ( "attachments",
                            `List
                              [ `Assoc
                                  [ ("index", `Int 0); ("filename", `String "a.pdf"); ("mime", `String "application/pdf");
                                    ("size", `Int 1234); ("downloadable", `Bool false); ("requires_plan", `String "pro") ] ] ) ] ) ])
            ] ];
      let m = B.get_message c addr "m1" in
      eq (s "text" m) "hi";
      match field "attachments" m with
      | `List (a :: _) -> eq (s "mime" a) "application/pdf"
      | _ -> failwith "no attachments");

  test "guard: the mock really refuses the long poll" (fun () ->
      refuse [];
      ignore (raises "Api_error" is_api (fun () -> B.wait_for_message ~timeout:1. c addr)));

  test "wait_for_message finds mail that had already arrived" (fun () ->
      refuse [ summary ];
      eq (B.wait_for_message ~timeout:5. c addr).id "m1";
      check (waited () = 0) "/wait was called");

  test "wait_for_code finds mail that had already arrived" (fun () ->
      refuse [ summary ];
      eq (B.wait_for_code ~timeout:5. c addr) "482913";
      check (waited () = 0) "/wait was called");

  test "unfiltered wait long-polls when the inbox is empty" (fun () ->
      reset [ route "GET" "/wait" [ js 200 (`Assoc [ ("message", summary) ]) ]; route "GET" "/messages" [ listing [] ] ];
      eq (B.wait_for_message ~timeout:5. c addr).id "m1";
      let w = List.filter path_ends_wait (requests ()) in
      check (List.length w = 1) "expected one /wait";
      eq ~what:"timeout" (s "timeout" (field "query" (List.hd w))) "5");

  test "filtered wait never long-polls" (fun () ->
      reset [ route "GET" "/wait" [ txt 500 "no" ]; route "GET" "/messages" [ listing []; listing [ summary ] ] ];
      eq (B.wait_for_message ~timeout:10. ~filters:[ `Subject "code"; `Has_code true ] c addr).id "m1";
      let r = requests () in
      let q = field "query" (List.nth r (List.length r - 1)) in
      eq (s "subject" q) "code";
      eq (s "has_code" q) "true";
      eq (s "limit" q) "1";
      check (waited () = 0) "/wait was called");

  test "honours the timeout across several long polls" (fun () ->
      reset
        [ route "GET" "/wait" [ js 200 (`Assoc [ ("message", `Null); ("timed_out", `Bool true) ]) ];
          route "GET" "/messages" [ listing [] ] ];
      let t = Unix.gettimeofday () in
      ignore (raises "No_message" (function B.No_message _ -> true | _ -> false) (fun () -> B.wait_for_message ~timeout:2.5 c addr));
      check (Unix.gettimeofday () -. t >= 2.4) "gave up early";
      check (waited () > 1) "expected more than one long poll");

  test "a short 429 during a wait pauses and keeps waiting; a long one raises" (fun () ->
      reset
        [ route "GET" "/wait"
            [ js ~h:[ ("Retry-After", "1") ] 429 (`Assoc [ ("error", `String "Too many concurrent wait requests.") ]);
              js 200 (`Assoc [ ("message", summary) ]) ];
          route "GET" "/messages" [ listing [] ] ];
      let t = Unix.gettimeofday () in
      eq (B.wait_for_message ~timeout:10. c addr).id "m1";
      check (Unix.gettimeofday () -. t >= 0.9) "did not pause";
      check (waited () = 2) "expected two /wait calls";
      reset
        [ route "GET" "/wait" [ js ~h:[ ("Retry-After", "3600") ] 429 (`Assoc [ ("error", `String "Daily limit reached.") ]) ];
          route "GET" "/messages" [ listing [] ] ];
      let t = Unix.gettimeofday () in
      (match raises "Api_error" is_api (fun () -> B.wait_for_message ~timeout:10. c addr) with
       | B.Api_error e -> check (e.status = 429) "status"
       | _ -> ());
      check (Unix.gettimeofday () -. t < 2.) "should not have waited");

  test "wait_for_code raises when no code could be extracted" (fun () ->
      reset
        [ route "GET" "/otp" [ js 200 (`Assoc [ ("message_id", `String "m1"); ("code", `Null); ("confidence", `String "none") ]) ];
          route "GET" "/messages" [ listing [ summary ] ] ];
      match raises "Extraction_error" (function B.Extraction_error _ -> true | _ -> false) (fun () -> B.wait_for_code ~timeout:2. c addr) with
      | B.Extraction_error { message_id; _ } -> check (message_id = Some "m1") "message id"
      | _ -> ());

  test "API error carries status, message, request id and retry-after" (fun () ->
      reset
        [ route "GET" "/usage"
            [ js ~h:[ ("Retry-After", "30") ] 429 (`Assoc [ ("error", `String "Slow down."); ("request_id", `String "req_1") ]) ] ];
      (match raises "Api_error" is_api (fun () -> B.get_usage c) with
       | B.Api_error e ->
           check (e.status = 429) "status";
           check (e.retry_after = Some 30) "retry after";
           check (e.request_id = Some "req_1") "request id";
           check (String.starts_with ~prefix:"best-tempmail: 429: Slow down." (B.api_error_to_string e)) "text"
       | _ -> ());
      reset [ route "GET" "/health" [ txt ~h:[ ("X-Request-ID", "edge-9") ] 502 "<html>Bad Gateway</html>" ] ];
      match raises "Api_error" is_api (fun () -> B.get_health c) with
      | B.Api_error e ->
          eq e.message "<html>Bad Gateway</html>";
          check (e.request_id = Some "edge-9") "header request id"
      | _ -> ());

  test "sends the key, keyless sends none, the key is never printable" (fun () ->
      reset [ route "GET" "/usage" [ js 200 (`Assoc [ ("plan", `String "free") ]) ] ];
      ignore (B.get_usage c);
      ignore (B.get_usage (B.create ~base_url:(mock ^ "/v1") ()));
      match requests () with
      | r1 :: r2 :: _ ->
          eq (s "x-api-key" (field "headers" r1)) key;
          check (field "x-api-key" (field "headers" r2) = `Null) "keyless sent a key";
          check (String.starts_with ~prefix:"best-tempmail-ocaml/" (s "user-agent" (field "headers" r1))) "user agent";
          let shown = B.to_string c ^ Format.asprintf "%a" B.pp c in
          check (try ignore (Str.search_forward (Str.regexp_string key) shown 0); false with Not_found -> true) "key leaked"
      | _ -> failwith "expected two requests");

  test "verifies webhook signatures" (fun () ->
      let body = {|{"event":"message.received","timestamp":1766829600,"address":"a@b.site","message":{"id":"m1","subject":"Hi"}}|} in
      let signature = "v1,EQb7/NtzC0YwoxYyuSJqowVb4/YJYDvErWCVykNThJM=" in
      let ev = B.verify_webhook ~tolerance:0 ~secret:"whsec_test" ~timestamp:"1766829600" ~signature body in
      eq (s "subject" (field "message" ev)) "Hi";
      let tampered = Str.global_replace (Str.regexp_string "Hi") "Ho" body in
      ignore (raises "Invalid_signature" is_sig (fun () ->
                  B.verify_webhook ~tolerance:0 ~secret:"whsec_test" ~timestamp:"1766829600" ~signature tampered));
      ignore (raises "Invalid_signature" is_sig (fun () ->
                  B.verify_webhook ~secret:"whsec_test" ~timestamp:"1766829600" ~signature body));
      ignore (raises "Invalid_signature" is_sig (fun () ->
                  B.verify_webhook ~tolerance:0 ~secret:"other" ~timestamp:"1766829600" ~signature body)));

  Printf.printf "\n%s\n" (if !failures = 0 then "all passed" else string_of_int !failures ^ " failed");
  exit (if !failures = 0 then 0 else 1)
