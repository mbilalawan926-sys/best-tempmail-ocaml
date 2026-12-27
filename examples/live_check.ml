(* Checks this package against the real API. Needs BTM_API_KEY. Exits 1 on any failure.
     dune exec examples/live_check.exe *)
module B = Best_tempmail

let () =
  let key = match Sys.getenv_opt "BTM_API_KEY" with Some k when k <> "" -> k | _ ->
    prerr_endline "BTM_API_KEY is not set; refusing to run a live check that would test nothing."; exit 1 in
  let c = B.create ~api_key:key () in
  let fails = ref 0 in
  let check name f =
    match f () with
    | "" -> print_endline ("PASS  " ^ name)
    | d -> Printf.printf "PASS  %s  (%s)\n%!" name d
    | exception e -> incr fails; Printf.printf "FAIL  %s: %s\n%!" name (Printexc.to_string e)
  in
  let times_out f = match f () with
    | _ -> failwith "no timeout"
    | exception B.No_message _ -> ()
  in
  check "usage" (fun () ->
      match B.get_usage c with `Assoc l -> (match List.assoc_opt "plan" l with Some (`String p) -> "plan " ^ p | _ -> "") | _ -> "");
  check "key not printable" (fun () ->
      (match Str.search_forward (Str.regexp_string key) (B.to_string c) 0 with
       | _ -> failwith "leaked" | exception Not_found -> ()); "");
  let a = (B.create_inbox c).address in
  check "create inbox" (fun () -> a);
  check "domains" (fun () -> if B.get_domains c = [] then failwith "empty" else "");
  check "every filter accepted" (fun () ->
      ignore (B.list_messages c a ~options:[ `From "a"; `To "+x"; `Has_code true; `Order `Oldest; `Limit 5 ]); "");
  check "filtered wait times out" (fun () ->
      times_out (fun () -> B.wait_for_message ~timeout:3. ~filters:[ `Subject "never" ] c a); "");
  check "unfiltered wait honours 60s" (fun () ->
      let t = Unix.gettimeofday () in
      times_out (fun () -> B.wait_for_message ~timeout:60. c a);
      let s = Unix.gettimeofday () -. t in
      if s < 59. then failwith "gave up early";
      Printf.sprintf "waited %.0fs" s);
  check "delete" (fun () -> B.delete_inbox c a; "");
  check "delete again" (fun () -> B.delete_inbox c a; "");
  print_endline (if !fails > 0 then Printf.sprintf "\n%d FAILED" !fails else "\nALL PASSED");
  exit (if !fails > 0 then 1 else 0)
