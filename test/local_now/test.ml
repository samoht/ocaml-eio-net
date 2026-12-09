(* connect(2), ERRORS: a nonblocking AF_UNIX connect reports EAGAIN when
   it cannot complete immediately. The kernel fixture establishes its own
   backlog refusal before the library is asked the same question. *)
let with_directory f =
  let dir = Fpath.v (Filename.temp_dir ~temp_dir:"." "local-now" "") in
  Fun.protect
    ~finally:(fun () -> Unix.rmdir (Fpath.to_string dir))
    (fun () -> f dir)

let with_listener path f =
  let fd = Unix.socket ~cloexec:true Unix.PF_UNIX Unix.SOCK_STREAM 0 in
  Fun.protect
    ~finally:(fun () -> Unix.close fd)
    (fun () ->
      Unix.bind fd (Unix.ADDR_UNIX (Fpath.to_string path));
      Fun.protect
        ~finally:(fun () -> Unix.unlink (Fpath.to_string path))
        (fun () ->
          Unix.listen fd 1;
          f fd))

let live () =
  with_directory @@ fun dir ->
  let rec under path n f =
    if n = 0 then f path
    else
      let child = Fpath.(path / String.make 48 'd') in
      Unix.mkdir (Fpath.to_string child) 0o700;
      Fun.protect
        ~finally:(fun () -> Unix.rmdir (Fpath.to_string child))
        (fun () -> under child (n - 1) f)
  in
  let check dir =
    let socket = Fpath.(dir / "socket") in
    with_directory @@ fun short ->
    let bound = Fpath.(short / "s") in
    with_listener bound @@ fun fd ->
    Unix.rename (Fpath.to_string bound) (Fpath.to_string socket);
    Fun.protect
      ~finally:(fun () ->
        Unix.rename (Fpath.to_string socket) (Fpath.to_string bound))
      (fun () ->
        Eio_main.run @@ fun _ ->
        Eio.Switch.run @@ fun sw ->
        let flow = Eio_net_unix.Local.connect_now ~sw socket in
        let listener =
          Eio_unix.Net.import_socket_listening ~sw ~close_unix:false fd
        in
        let peer, _ = Eio.Net.accept ~sw listener in
        Eio.Flow.copy_string "ready" flow;
        Eio.Flow.shutdown flow `Send;
        Alcotest.(check string)
          "the immediate connection carries the exact bytes" "ready"
          (Eio.Buf_read.parse_exn ~max_size:5 (Eio.Buf_read.take 5) peer))
  in
  check dir;
  under dir 4 check

(* A directory with search permission alone resolves a path through it and
   refuses its own open(2): a connect that opens the socket's directory,
   rather than addressing a path that fits, fails there with EACCES. *)
let unreadable () =
  with_directory @@ fun dir ->
  let socket = Fpath.(dir / "s") in
  with_listener socket @@ fun fd ->
  let d = Fpath.to_string dir in
  Unix.chmod d 0o100;
  Fun.protect
    ~finally:(fun () -> Unix.chmod d 0o700)
    (fun () ->
      Eio_main.run @@ fun _ ->
      Eio.Switch.run @@ fun sw ->
      let flow = Eio_net_unix.Local.connect_now ~sw socket in
      let listener =
        Eio_unix.Net.import_socket_listening ~sw ~close_unix:false fd
      in
      let peer, _ = Eio.Net.accept ~sw listener in
      Eio.Flow.copy_string "ready" flow;
      Eio.Flow.shutdown flow `Send;
      Alcotest.(check string)
        "a path through an unreadable directory connects" "ready"
        (Eio.Buf_read.parse_exn ~max_size:5 (Eio.Buf_read.take 5) peer))

let error path =
  Eio_main.run @@ fun _ ->
  Eio.Switch.run @@ fun sw ->
  match Eio_net_unix.Local.connect_now ~sw path with
  | _ -> failwith "the native endpoint must refuse"
  | exception (Eio.Io _ as ex) -> (
      match Eio_net_unix.unix_error ex with
      | Some (code, _, _) -> code
      | None ->
          Fmt.failwith "missing native metadata: %s" (Printexc.to_string ex))

let failures () =
  with_directory @@ fun dir ->
  let socket = Fpath.(dir / "socket") in
  Alcotest.(check bool)
    "the absent path keeps ENOENT" true
    (error socket = Unix.ENOENT);
  let fd = Unix.socket ~cloexec:true Unix.PF_UNIX Unix.SOCK_STREAM 0 in
  Unix.bind fd (Unix.ADDR_UNIX (Fpath.to_string socket));
  Unix.close fd;
  Fun.protect
    ~finally:(fun () -> Unix.unlink (Fpath.to_string socket))
    (fun () ->
      Alcotest.(check bool)
        "a stale socket keeps ECONNREFUSED" true
        (error socket = Unix.ECONNREFUSED))

let saturated socket =
  let held = ref [] in
  Fun.protect
    ~finally:(fun () -> List.iter Unix.close !held)
    (fun () ->
      let rec fill remaining =
        if remaining = 0 then failwith "the native backlog did not fill";
        let fd = Unix.socket ~cloexec:true Unix.PF_UNIX Unix.SOCK_STREAM 0 in
        held := fd :: !held;
        Unix.set_nonblock fd;
        match Unix.connect fd (Unix.ADDR_UNIX (Fpath.to_string socket)) with
        | () -> fill (remaining - 1)
        | exception Unix.Unix_error (code, _, _) -> (
            match code with
            | Unix.EAGAIN | Unix.EWOULDBLOCK | Unix.EINPROGRESS
            | Unix.ECONNREFUSED ->
                code
            | _ -> raise (Unix.Unix_error (code, "connect fixture", "")))
      in
      let expected = fill 64 in
      match (error socket, expected) with
      | Unix.EAGAIN, Unix.EAGAIN
      | Unix.EWOULDBLOCK, Unix.EWOULDBLOCK
      | Unix.EINPROGRESS, Unix.EINPROGRESS
      | Unix.ECONNREFUSED, Unix.ECONNREFUSED ->
          ()
      | got, expected ->
          Fmt.failwith "backlog refusal: expected %s, got %s"
            (Unix.error_message expected)
            (Unix.error_message got))

let backlog () =
  with_directory @@ fun dir ->
  let socket = Fpath.(dir / "socket") in
  with_listener socket @@ fun _ ->
  (* A blocking native mutation stops its scheduler too. The child owns a
     two-second alarm so its parent's exact exit-status assertion catches it
     without leaving an unbounded thread or a running child behind. *)
  match Unix.fork () with
  | 0 -> (
      Sys.set_signal Sys.sigalrm Sys.Signal_default;
      ignore (Unix.alarm 2);
      try
        saturated socket;
        Unix._exit 0
      with (Failure _ | Unix.Unix_error _ | Eio.Io _) as ex ->
        Fmt.epr "%s@." (Printexc.to_string ex);
        Unix._exit 1)
  | pid ->
      let _, status =
        Eio_main.run @@ fun _ ->
        Eio_unix.run_in_systhread ~label:"local-now-child" (fun () ->
            Unix.waitpid [] pid)
      in
      Alcotest.(check bool)
        "the saturated connect returns its exact refusal before the alarm" true
        (match status with Unix.WEXITED 0 -> true | _ -> false)

let () =
  Alcotest.run "local immediate connection"
    [
      ( "local_now",
        [
          Alcotest.test_case "a usable short and long connection" `Quick live;
          Alcotest.test_case "a short path in an unreadable directory" `Quick
            unreadable;
          Alcotest.test_case "native missing and stale errors" `Quick failures;
          Alcotest.test_case "an independently full backlog" `Quick backlog;
        ] );
    ]
