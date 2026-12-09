(* Eio_unix.Err.v specifies the Eio.Io representation of a Unix error.
   Reading that representation preserves the kernel tuple, including inside
   Eio's filesystem and network classifications. *)

let error = Alcotest.testable (Fmt.using Unix.error_message Fmt.string) ( = )
let tuple = Alcotest.(option (triple error string string))

let errors =
  [
    Unix.EADDRINUSE;
    EADDRNOTAVAIL;
    EACCES;
    EPERM;
    ENOENT;
    EEXIST;
    ENOSYS;
    EOPNOTSUPP;
    ENETUNREACH;
    EHOSTUNREACH;
    ECONNREFUSED;
    ECONNRESET;
    ECONNABORTED;
    EPIPE;
    EMFILE;
    ENFILE;
  ]

let check wrap =
  List.iter
    (fun errno ->
      List.iter
        (fun call ->
          Alcotest.check tuple
            (Unix.error_message errno ^ ": " ^ call)
            (Some (errno, call, "address"))
            (Eio_net_unix.unix_error (wrap errno call "address")))
        [ "bind"; "listen"; "connect"; "unlink" ])
    errors

let test_raw () =
  check (fun errno call arg -> Unix.Unix_error (errno, call, arg))

let test_eio () = check Eio_unix.Err.v

type Eio.Exn.Backend.t += Alien of string

let test_no_metadata () =
  List.iter
    (fun exn ->
      Alcotest.check tuple "no fabricated kernel tuple" None
        (Eio_net_unix.unix_error exn))
    [
      Eio.Time.Timeout;
      Failure "Unix_error (Address already in use, bind, address)";
      Eio.Exn.create (Eio.Exn.X (Alien "EADDRINUSE"));
      Eio.Fs.err (Permission_denied (Alien "EACCES"));
      Eio.Net.err (Connection_reset (Alien "ECONNRESET"));
    ]

let test_discarded_metadata () =
  (* These classifications carry no backend value. The code must not guess
     ELOOP rather than EMLINK from Symlink, nor fabricate an operation name. *)
  List.iter
    (fun errno ->
      Alcotest.check tuple "discarded metadata stays absent" None
        (Eio_net_unix.unix_error (Eio_unix.Err.v errno "bind" "address")))
    [ Unix.ELOOP; EMLINK; ENOPROTOOPT ]

let suite =
  ( "unix_error",
    [
      Alcotest.test_case "raw errors retain the exact kernel tuple" `Quick
        test_raw;
      Alcotest.test_case "classified Eio errors retain the exact kernel tuple"
        `Quick test_eio;
      Alcotest.test_case "another backend has no Unix metadata" `Quick
        test_no_metadata;
      Alcotest.test_case "a classification can discard its metadata" `Quick
        test_discarded_metadata;
    ] )
