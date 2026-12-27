# best-tempmail for OCaml

Disposable email inboxes for automated tests. Create a throwaway address, wait for the
email, and get the verification code or the link to click. Uses ocurl and yojson.

```sh
opam pin add best-tempmail https://github.com/mbilalawan926-sys/best-tempmail-ocaml.git
```

```ocaml
(* dune: (libraries best-tempmail) *)
let client = Best_tempmail.create ?api_key:(Sys.getenv_opt "BTM_API_KEY") ()

let () =
  Best_tempmail.with_inbox client (fun inbox ->   (* deleted afterwards, even if this raises *)
      sign_up inbox.address;
      let code = Best_tempmail.wait_for_code ~timeout:60. ~filters:[ `Subject "verify" ] client inbox.address in
      print_endline code)
```

Get a key at [best-tempmail.com/api](https://best-tempmail.com/api). Without one the free
tier applies.

## What the wait does right

- It looks at mail that **already arrived** before long-polling, so a fast email is never missed.
- With a filter it polls the listing instead, because the long poll cannot filter.
- The timeout is yours: it keeps waiting across as many 50-second polls as it takes.
- `wait_for_code` raises `Extraction_error` if the mail held no code, rather than returning "".

## Search

```ocaml
Best_tempmail.list_messages client address
  ~options:[ `From "github"; `Subject "verify"; `To "+signup"; `Body "click"; `Exclude_from "newsletter";
             `Attachment_type "pdf"; `Has_code true; `Order `Oldest; `Limit 50 ]
```

Filters are typed, so a misspelt one does not compile instead of quietly matching everything.

## Errors

`Api_error` (with `status`, `message`, `request_id`, `retry_after`), `No_message`,
`Extraction_error` (with `message_id`), `Invalid_signature`, `Transport_error`. All print
readably through `Printexc.to_string`. Deleting an inbox that is already gone is not an error.
`Best_tempmail.to_string client` never shows your key.

## Webhooks

```ocaml
(* timestamp and signature come from the delivery's headers *)
let event = Best_tempmail.verify_webhook ~secret ~timestamp ~signature raw_body
```

Pass the raw body exactly as received. It raises `Invalid_signature` on a bad signature or a
timestamp more than 5 minutes off. SHA-256 is built in, so no crypto library is needed.

## Tests

```sh
python3 tests/mock_server.py 8765 &
dune test
```

MIT licensed.
