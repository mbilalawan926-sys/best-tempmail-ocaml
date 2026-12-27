(* Disposable email inboxes for automated tests. See best_tempmail.mli. *)

let version = "1.0.0"
let default_base_url = "https://api.best-tempmail.com/v1"
let max_server_wait = 50
let poll_interval = 2.0
let default_backoff = 5 (* seconds, when a 429 inside a wait gives no Retry-After *)
let max_backoff = 30 (* a longer Retry-After is a real limit: raise it *)

(* ------------------------------------------------------------------ errors *)

type api_error = {
  status : int;
  message : string;
  request_id : string option;
  retry_after : int option;
  upgrade : string option;
}

exception Api_error of api_error
exception No_message of string
exception Extraction_error of { message_id : string option; confidence : string option; text : string }
exception Invalid_signature of string
exception Transport_error of string

let api_error_to_string e =
  let b = Buffer.create 64 in
  Buffer.add_string b ("best-tempmail: " ^ string_of_int e.status);
  if e.message <> "" then Buffer.add_string b (": " ^ e.message);
  Option.iter (fun r -> Buffer.add_string b (Printf.sprintf " (retry after %ds)" r)) e.retry_after;
  Option.iter (fun u -> Buffer.add_string b (" (see " ^ u ^ ")")) e.upgrade;
  Option.iter (fun r -> Buffer.add_string b (" [request " ^ r ^ "]")) e.request_id;
  Buffer.contents b

let () =
  Printexc.register_printer (function
    | Api_error e -> Some (api_error_to_string e)
    | No_message t | Invalid_signature t | Transport_error t -> Some t
    | Extraction_error { text; _ } -> Some text
    | _ -> None)

(* ------------------------------------------------------------------ client *)

type t = { key : string option; base_url : string; timeout : int }

let create ?api_key ?(base_url = default_base_url) ?(timeout = 90) () =
  let key = match api_key with Some "" | None -> None | Some k -> Some k in
  let rec strip s =
    if String.length s > 0 && s.[String.length s - 1] = '/' then strip (String.sub s 0 (String.length s - 1)) else s
  in
  { key; base_url = strip base_url; timeout }

(* Never contains the key: test output and CI logs are not private. *)
let to_string c =
  Printf.sprintf "Best_tempmail.client(%s, key=%s)" c.base_url (if c.key = None then "none" else "set")

let pp fmt c = Format.pp_print_string fmt (to_string c)

let escape s =
  let b = Buffer.create (String.length s * 3) in
  String.iter
    (fun ch ->
      match ch with
      | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '-' | '.' | '_' | '~' -> Buffer.add_char b ch
      | _ -> Buffer.add_string b (Printf.sprintf "%%%02X" (Char.code ch)))
    s;
  Buffer.contents b

let field k = function `Assoc l -> (try List.assoc k l with Not_found -> `Null) | _ -> `Null
let str k j = match field k j with `String s -> Some s | _ -> None

let () = Curl.global_init Curl.CURLINIT_GLOBALALL

let lowercase_header line =
  match String.index_opt line ':' with
  | None -> None
  | Some i ->
      let name = String.lowercase_ascii (String.trim (String.sub line 0 i)) in
      let value = String.trim (String.sub line (i + 1) (String.length line - i - 1)) in
      Some (name, value)

let request c meth path ?(query = []) ?body () =
  let qs =
    match query with
    | [] -> ""
    | q -> "?" ^ String.concat "&" (List.map (fun (k, v) -> escape k ^ "=" ^ escape v) q)
  in
  let h = Curl.init () in
  Fun.protect ~finally:(fun () -> Curl.cleanup h) @@ fun () ->
  let buf = Buffer.create 4096 in
  let headers = ref [] in
  Curl.set_url h (c.base_url ^ path ^ qs);
  Curl.set_customrequest h meth;
  Curl.set_followlocation h false;
  Curl.set_timeout h c.timeout;
  Curl.set_useragent h ("best-tempmail-ocaml/" ^ version);
  let hdrs =
    ("Accept: application/json" :: (match c.key with Some k -> [ "x-api-key: " ^ k ] | None -> []))
    @ match body with Some _ -> [ "Content-Type: application/json" ] | None -> []
  in
  Curl.set_httpheader h (hdrs @ [ "Expect:" ]);
  (match body with
   | Some j ->
       let s = Yojson.Safe.to_string j in
       Curl.set_postfields h s;
       Curl.set_postfieldsize h (String.length s)
   | None -> if meth = "POST" then (Curl.set_postfields h ""; Curl.set_postfieldsize h 0));
  Curl.set_writefunction h (fun s -> Buffer.add_string buf s; String.length s);
  Curl.set_headerfunction h (fun line ->
      (match lowercase_header line with Some kv -> headers := kv :: !headers | None -> ());
      String.length line);
  (try Curl.perform h
   with Curl.CurlException (_, _, msg) ->
     raise (Transport_error (Printf.sprintf "best-tempmail: %s %s: %s" meth path msg)));
  let code = Curl.get_responsecode h in
  let raw = Buffer.contents buf in
  if code >= 200 && code <= 299 then (raw, !headers)
  else
    let p = match Yojson.Safe.from_string raw with `Assoc _ as o -> Some o | _ -> None | exception _ -> None in
    let pf k = Option.bind p (str k) in
    let message =
      match (pf "error", pf "message") with
      | Some m, _ | None, Some m -> m
      | None, None ->
          let t = String.trim raw in
          if String.length t > 200 then String.sub t 0 200 ^ "..." else t
    in
    let hdr n = List.assoc_opt n !headers in
    let request_id = match pf "request_id" with Some r -> Some r | None -> hdr "x-request-id" in
    let retry_after = Option.bind (hdr "retry-after") int_of_string_opt in
    raise (Api_error { status = code; message; request_id; retry_after; upgrade = pf "upgrade" })

let call c meth path ?query ?body () =
  let raw, _ = request c meth path ?query ?body () in
  if String.trim raw = "" then `Assoc []
  else
    try Yojson.Safe.from_string raw
    with _ -> raise (Transport_error (Printf.sprintf "best-tempmail: %s %s returned something that is not JSON" meth path))

(* ----------------------------------------------------------------- inboxes *)

type inbox = { address : string; created_at : string option; expires_at : string option; raw : Yojson.Safe.t }

let create_inbox ?username ?domain ?lifetime_minutes c =
  let fields =
    (match username with Some u when u <> "" -> [ ("username", `String u) ] | _ -> [])
    @ (match domain with Some d when d <> "" -> [ ("domain", `String d) ] | _ -> [])
    @ match lifetime_minutes with Some n when n > 0 -> [ ("lifetime_minutes", `Int n) ] | _ -> []
  in
  let body = if fields = [] then None else Some (`Assoc fields) in
  let j = call c "POST" "/inboxes" ?body () in
  match str "address" j with
  | Some address -> { address; created_at = str "created_at" j; expires_at = str "expires_at" j; raw = j }
  | None -> raise (Transport_error "best-tempmail: inbox created but the response carried no address")

let create_inboxes ?domain c count =
  if count < 1 || count > 50 then invalid_arg "count must be between 1 and 50";
  let fields = ("count", `Int count) :: (match domain with Some d -> [ ("domain", `String d) ] | None -> []) in
  call c "POST" "/inboxes/bulk" ~body:(`Assoc fields) ()

let get_inbox c address = call c "GET" ("/inboxes/" ^ escape address) ()

let delete_inbox c address =
  try ignore (call c "DELETE" ("/inboxes/" ^ escape address) ()) with Api_error { status = 404; _ } -> ()

let get_domains c =
  match field "domains" (call c "GET" "/domains" ()) with
  | `List l -> List.filter_map (function `String s -> Some s | _ -> None) l
  | _ -> []

let with_inbox ?username ?domain ?lifetime_minutes c f =
  let inbox = create_inbox ?username ?domain ?lifetime_minutes c in
  Fun.protect ~finally:(fun () -> try delete_inbox c inbox.address with _ -> ()) (fun () -> f inbox)

(* ---------------------------------------------------------------- messages *)

type message_summary = {
  id : string;
  from : string option;
  to_ : string option;
  subject : string option;
  date : string option;
  has_attachments : bool;
  summary_raw : Yojson.Safe.t;
}

let to_summary j =
  {
    id = Option.value ~default:"" (str "id" j);
    from = str "from" j;
    to_ = str "to" j;
    subject = str "subject" j;
    date = str "date" j;
    has_attachments = field "has_attachments" j = `Bool true;
    summary_raw = j;
  }

type filter =
  [ `From of string
  | `Subject of string
  | `Q of string
  | `To of string
  | `Body of string
  | `Exclude_from of string
  | `Exclude_subject of string
  | `Attachment_name of string
  | `Attachment_type of string
  | `Has_attachments of bool
  | `Has_code of bool
  | `Has_link of bool
  | `Since of string
  | `Until of string ]

type list_option = [ filter | `Limit of int | `Offset of int | `Order of [ `Newest | `Oldest ] ]

let param_order =
  [ "limit"; "offset"; "order"; "from"; "subject"; "q"; "to"; "body"; "exclude_from"; "exclude_subject";
    "attachment_name"; "attachment_type"; "has_attachments"; "has_code"; "has_link"; "since"; "until" ]

let pair : list_option -> (string * string) option = function
  | `Limit n ->
      if n < 1 || n > 200 then invalid_arg "limit must be between 1 and 200";
      Some ("limit", string_of_int n)
  | `Offset n ->
      if n < 0 || n > 5000 then invalid_arg "offset must be between 0 and 5000";
      Some ("offset", string_of_int n)
  | `Order `Newest -> Some ("order", "newest")
  | `Order `Oldest -> Some ("order", "oldest")
  | `Has_attachments b -> Some ("has_attachments", string_of_bool b)
  | `Has_code b -> Some ("has_code", string_of_bool b)
  | `Has_link b -> Some ("has_link", string_of_bool b)
  | ( `From s | `Subject s | `Q s | `To s | `Body s | `Exclude_from s | `Exclude_subject s | `Attachment_name s
    | `Attachment_type s | `Since s | `Until s ) as f ->
      let k =
        match f with
        | `From _ -> "from" | `Subject _ -> "subject" | `Q _ -> "q" | `To _ -> "to" | `Body _ -> "body"
        | `Exclude_from _ -> "exclude_from" | `Exclude_subject _ -> "exclude_subject"
        | `Attachment_name _ -> "attachment_name" | `Attachment_type _ -> "attachment_type"
        | `Since _ -> "since" | `Until _ -> "until"
      in
      if s = "" then None
      else if String.length s > 200 then invalid_arg (k ^ " is longer than 200 characters")
      else Some (k, s)

(* Documented order, last value wins, whatever order they were given in. *)
let build (opts : list_option list) =
  let given = List.filter_map pair opts in
  List.filter_map
    (fun k ->
      match List.filter (fun (k', _) -> k' = k) given with
      | [] -> None
      | l -> Some (List.nth l (List.length l - 1)))
    param_order

let list_messages ?(options = []) c address =
  call c "GET" ("/inboxes/" ^ escape address ^ "/messages") ~query:(build options) ()

let get_message c address id =
  field "message" (call c "GET" ("/inboxes/" ^ escape address ^ "/messages/" ^ escape id) ())

let get_otp c address id = call c "GET" ("/inboxes/" ^ escape address ^ "/messages/" ^ escape id ^ "/otp") ()
let get_links c address id = call c "GET" ("/inboxes/" ^ escape address ^ "/messages/" ^ escape id ^ "/links") ()

let download_attachment c address id index =
  if index < 0 then invalid_arg "attachment index must not be negative";
  fst
    (request c "GET"
       (Printf.sprintf "/inboxes/%s/messages/%s/attachments/%d" (escape address) (escape id) index)
       ())

(* ------------------------------------------------------------------- waits *)

let first_message j = match field "messages" j with `List (m :: _) -> Some m | _ -> None

(* Looks at mail that ALREADY arrived first: the long poll signals mail
   arriving and cannot see a message that landed before the call. With a
   filter it polls the listing, because the long poll cannot filter. The
   timeout is the caller's, across as many requests as it takes. *)
let wait_for_message ?(timeout = 60.0) ?(filters : filter list = []) c address =
  let q0 = build (filters :> list_option list) in
  let filtered = q0 <> [] in
  let q = q0 @ [ ("limit", "1") ] in
  let path = "/inboxes/" ^ escape address in
  let start = Unix.gettimeofday () in
  let deadline = start +. timeout in
  (* A short 429 inside a wait (for example too many waits open on one key)
     means "try again in a moment", not "give up". Longer limits still raise.
     None comes back after pausing when the server said it is busy. *)
  let attempt p query =
    match call c "GET" p ~query () with
    | j -> Some j
    | exception (Api_error { status = 429; retry_after; _ } as e) ->
        let pause = Option.value ~default:default_backoff retry_after in
        if pause > max_backoff then raise e;
        let left = deadline -. Unix.gettimeofday () in
        if left > 0. then Unix.sleepf (Float.min left (float_of_int pause));
        None
  in
  match Option.bind (attempt (path ^ "/messages") q) first_message with
  | Some m -> to_summary m
  | None ->
      let rec loop () =
        let now = Unix.gettimeofday () in
        if now >= deadline then
          raise (No_message (Printf.sprintf "best-tempmail: no matching message arrived at %s within %.1fs" address (now -. start)))
        else
          let left = deadline -. now in
          if filtered then (
            Unix.sleepf (Float.min left poll_interval);
            match Option.bind (attempt (path ^ "/messages") q) first_message with
            | Some m -> to_summary m
            | None -> loop ())
          else
            let secs = max 1 (min max_server_wait (int_of_float (Float.ceil left))) in
            match attempt (path ^ "/wait") [ ("timeout", string_of_int secs) ] with
            | None -> loop ()
            | Some w -> (
                match (field "timed_out" w, field "message" w) with
                | `Bool true, _ -> loop ()
                | _, (`Assoc _ as m) -> to_summary m
                | _ -> loop ())
      in
      loop ()

let wait_for_otp ?timeout ?filters c address =
  let m = wait_for_message ?timeout ?filters c address in
  get_otp c address m.id

let wait_for_code ?timeout ?filters c address =
  let r = wait_for_otp ?timeout ?filters c address in
  match str "code" r with
  | Some code when code <> "" -> code
  | _ ->
      let message_id = str "message_id" r in
      raise
        (Extraction_error
           { message_id; confidence = str "confidence" r;
             text = Printf.sprintf "best-tempmail: message %s arrived but no verification code could be extracted from it"
                 (Option.value ~default:"?" message_id) })

let wait_for_action_url ?timeout ?filters c address =
  let m = wait_for_message ?timeout ?filters c address in
  let l = get_links c address m.id in
  match str "action_url" l with
  | Some u when u <> "" -> u
  | _ ->
      let message_id = str "message_id" l in
      raise
        (Extraction_error
           { message_id; confidence = str "confidence" l;
             text = Printf.sprintf "best-tempmail: message %s arrived but no clear call-to-action link was found in it"
                 (Option.value ~default:"?" message_id) })

let get_usage c = call c "GET" "/usage" ()
let get_health c = call c "GET" "/health" ()

(* ---------------------------------------------------------------- webhooks *)
(* SHA-256 and HMAC written out (FIPS 180-4, RFC 2104) so webhook checks
   need no crypto library. 63-bit native ints, masked to 32 bits. *)

let k256 =
  [| 0x428a2f98; 0x71374491; 0xb5c0fbcf; 0xe9b5dba5; 0x3956c25b; 0x59f111f1; 0x923f82a4; 0xab1c5ed5;
     0xd807aa98; 0x12835b01; 0x243185be; 0x550c7dc3; 0x72be5d74; 0x80deb1fe; 0x9bdc06a7; 0xc19bf174;
     0xe49b69c1; 0xefbe4786; 0x0fc19dc6; 0x240ca1cc; 0x2de92c6f; 0x4a7484aa; 0x5cb0a9dc; 0x76f988da;
     0x983e5152; 0xa831c66d; 0xb00327c8; 0xbf597fc7; 0xc6e00bf3; 0xd5a79147; 0x06ca6351; 0x14292967;
     0x27b70a85; 0x2e1b2138; 0x4d2c6dfc; 0x53380d13; 0x650a7354; 0x766a0abb; 0x81c2c92e; 0x92722c85;
     0xa2bfe8a1; 0xa81a664b; 0xc24b8b70; 0xc76c51a3; 0xd192e819; 0xd6990624; 0xf40e3585; 0x106aa070;
     0x19a4c116; 0x1e376c08; 0x2748774c; 0x34b0bcb5; 0x391c0cb3; 0x4ed8aa4a; 0x5b9cca4f; 0x682e6ff3;
     0x748f82ee; 0x78a5636f; 0x84c87814; 0x8cc70208; 0x90befffa; 0xa4506ceb; 0xbef9a3f7; 0xc67178f2 |]

let mask = 0xffffffff
let rotr x n = ((x lsr n) lor (x lsl (32 - n))) land mask

let sha256 msg =
  let h = [| 0x6a09e667; 0xbb67ae85; 0x3c6ef372; 0xa54ff53a; 0x510e527f; 0x9b05688c; 0x1f83d9ab; 0x5be0cd19 |] in
  let len = String.length msg in
  let padlen = (55 - len) land 63 in
  let b = Buffer.create (len + 72) in
  Buffer.add_string b msg;
  Buffer.add_char b '\x80';
  Buffer.add_string b (String.make padlen '\x00');
  Buffer.add_int64_be b (Int64.mul (Int64.of_int len) 8L);
  let m = Buffer.contents b in
  let w = Array.make 64 0 in
  for chunk = 0 to (String.length m / 64) - 1 do
    for i = 0 to 15 do
      w.(i) <- Int32.to_int (String.get_int32_be m ((chunk * 64) + (i * 4))) land mask
    done;
    for i = 16 to 63 do
      let s0 = rotr w.(i - 15) 7 lxor rotr w.(i - 15) 18 lxor (w.(i - 15) lsr 3) in
      let s1 = rotr w.(i - 2) 17 lxor rotr w.(i - 2) 19 lxor (w.(i - 2) lsr 10) in
      w.(i) <- (w.(i - 16) + s0 + w.(i - 7) + s1) land mask
    done;
    let a = ref h.(0) and bb = ref h.(1) and cc = ref h.(2) and d = ref h.(3) in
    let e = ref h.(4) and f = ref h.(5) and g = ref h.(6) and hh = ref h.(7) in
    for i = 0 to 63 do
      let s1 = rotr !e 6 lxor rotr !e 11 lxor rotr !e 25 in
      let ch = !e land !f lxor (lnot !e land mask land !g) in
      let t1 = (!hh + s1 + ch + k256.(i) + w.(i)) land mask in
      let s0 = rotr !a 2 lxor rotr !a 13 lxor rotr !a 22 in
      let maj = !a land !bb lxor (!a land !cc) lxor (!bb land !cc) in
      let t2 = (s0 + maj) land mask in
      hh := !g; g := !f; f := !e; e := (!d + t1) land mask;
      d := !cc; cc := !bb; bb := !a; a := (t1 + t2) land mask
    done;
    List.iteri (fun i v -> h.(i) <- (h.(i) + v) land mask) [ !a; !bb; !cc; !d; !e; !f; !g; !hh ]
  done;
  let out = Buffer.create 32 in
  Array.iter (fun v -> Buffer.add_int32_be out (Int32.of_int v)) h;
  Buffer.contents out

let hmac_sha256 ~key data =
  let key = if String.length key > 64 then sha256 key else key in
  let key = key ^ String.make (64 - String.length key) '\x00' in
  let pad c = String.map (fun ch -> Char.chr (Char.code ch lxor c)) key in
  sha256 (pad 0x5c ^ sha256 (pad 0x36 ^ data))

let base64 s =
  let tbl = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/" in
  let b = Buffer.create ((String.length s + 2) / 3 * 4) in
  let n = String.length s in
  let byte i = if i < n then Char.code s.[i] else 0 in
  let i = ref 0 in
  while !i < n do
    let v = (byte !i lsl 16) lor (byte (!i + 1) lsl 8) lor byte (!i + 2) in
    Buffer.add_char b tbl.[(v lsr 18) land 63];
    Buffer.add_char b tbl.[(v lsr 12) land 63];
    Buffer.add_char b (if !i + 1 < n then tbl.[(v lsr 6) land 63] else '=');
    Buffer.add_char b (if !i + 2 < n then tbl.[v land 63] else '=');
    i := !i + 3
  done;
  Buffer.contents b

let verify_webhook ?(tolerance = 300) ~secret ~timestamp ~signature body =
  if secret = "" then invalid_arg "a signing secret is required";
  if timestamp = "" || signature = "" then raise (Invalid_signature "best-tempmail: missing timestamp or signature");
  let provided =
    String.trim
      (match String.index_opt signature ',' with
       | Some i -> String.sub signature (i + 1) (String.length signature - i - 1)
       | None -> signature)
  in
  let expected = base64 (hmac_sha256 ~key:secret (timestamp ^ "." ^ body)) in
  (* Constant time once the lengths match. *)
  let diff = ref (if String.length expected = String.length provided then 0 else 1) in
  if !diff = 0 then String.iteri (fun i ch -> diff := !diff lor (Char.code ch lxor Char.code provided.[i])) expected;
  if !diff <> 0 then raise (Invalid_signature "best-tempmail: webhook signature does not match");
  (if tolerance > 0 then
     match float_of_string_opt timestamp with
     | None -> raise (Invalid_signature "best-tempmail: timestamp is not a unix time")
     | Some t ->
         if Float.abs (Unix.time () -. t) > float_of_int tolerance then
           raise (Invalid_signature "best-tempmail: timestamp outside the tolerance"));
  try Yojson.Safe.from_string body with _ -> raise (Invalid_signature "best-tempmail: body is not JSON")
