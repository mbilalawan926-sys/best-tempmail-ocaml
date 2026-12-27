(lang dune 3.0)

(name best-tempmail)

(generate_opam_files true)

(source
 (github mbilalawan926-sys/best-tempmail-ocaml))

(license MIT)

(authors "best-tempmail.com")

(maintainers "best-tempmail.com")

(homepage "https://best-tempmail.com/api")

(package
 (name best-tempmail)
 (synopsis "Disposable email inboxes for automated tests")
 (description
  "Create a throwaway address, wait for the signup email, and get the verification code or the link to click, from the best-tempmail.com API.")
 (depends
  (ocaml
   (>= 4.14))
  (ocurl
   (>= 0.9.2))
  (yojson
   (>= 2.0))))
