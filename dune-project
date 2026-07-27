(lang dune 3.15)
(name learningabook)
(package
  (name learningabook)
  (synopsis "A textbook-as-a-platform ebook reader")
  (depends
    bogue
    tsdl
    sqlite3
    cohttp-lwt-unix
    yojson)
  )
