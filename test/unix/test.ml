(* sockaddr_un bounds the address passed to bind, independently of the
   launcher's TMPDIR. Relative scratch keeps short fixtures short. *)
let with_scratch f () =
  let root = Fmt.kstr Fpath.v "sockets-%d" (Unix.getpid ()) in
  let root_name = Fpath.to_string root in
  let before = Filename.get_temp_dir_name () in
  Eio_main.run (fun env ->
      Eio.Path.mkdir ~perm:0o700 Eio.Path.(Eio.Stdenv.cwd env / root_name));
  Fun.protect
    ~finally:(fun () ->
      Filename.set_temp_dir_name before;
      Eio_main.run (fun env ->
          Eio.Path.rmtree Eio.Path.(Eio.Stdenv.cwd env / root_name)))
    (fun () ->
      Filename.set_temp_dir_name root_name;
      f ())

let with_scratch_suite (name, cases) =
  (name, List.map (fun (name, speed, f) -> (name, speed, with_scratch f)) cases)

let () =
  Alcotest.run "eio-net.unix"
    [
      Test_eio_net_unix.suite;
      with_scratch_suite Test_local.suite;
      Test_interface.suite;
      Test_unix_error.suite;
    ]
