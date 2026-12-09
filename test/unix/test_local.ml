(* A listening socket bound where a socket address reaches, then moved to
   [path], which may be longer: a socket is reached by the file it is, not by
   the name it was bound to. *)
let listen_at ~sw path =
  let short = Filename.concat (Filename.temp_dir "listen" "") "s" in
  let fd = Unix.socket ~cloexec:true Unix.PF_UNIX Unix.SOCK_STREAM 0 in
  Unix.bind fd (Unix.ADDR_UNIX short);
  Unix.listen fd 4;
  Unix.rename short path;
  Eio_unix.Net.import_socket_listening ~sw ~close_unix:true fd

(* A server at [path] answering each connection with what it read,
   prefixed. *)
let with_server ~sw path f =
  let listening = listen_at ~sw path in
  Eio.Fiber.fork_daemon ~sw (fun () ->
      let rec serve () =
        let flow, _ = Eio.Net.accept ~sw listening in
        (try
           let got =
             Eio.Buf_read.parse_exn ~max_size:4096 Eio.Buf_read.take_all flow
           in
           Eio.Flow.copy_string ("echo:" ^ got) flow
         with End_of_file | Eio.Io _ -> ());
        (try Eio.Flow.close flow with Eio.Io _ -> ());
        serve ()
      in
      serve ());
  f ()

let exchange ~sw ~net path =
  let flow =
    Eio_net_unix.Local.connect Eio_net_unix.Local.Generic ~sw
      ~net:(net :> [ `Generic ] Eio.Net.ty Eio.Resource.t)
      (Fpath.v path)
  in
  Eio.Flow.copy_string "ping" flow;
  Eio.Flow.shutdown flow `Send;
  Eio.Buf_read.parse_exn ~max_size:4096 Eio.Buf_read.take_all flow

(* A directory whose path is [n] bytes or more. *)
let deep n =
  let rec go d =
    if String.length d >= n then d
    else
      let d = Filename.concat d "a-directory-name-of-some-length" in
      Unix.mkdir d 0o700;
      go d
  in
  go (Filename.temp_dir "deep" "")

(* Git reaches a socket by a path of any length (unix-socket.c). Here one of
   more than 200 bytes, which no sockaddr_un holds (104 bytes on macOS, 108
   on Linux), and a short one. *)
let test_local_connect () =
  Eio_main.run @@ fun env ->
  let net = Eio.Stdenv.net env in
  Eio.Switch.run @@ fun sw ->
  let long = Filename.concat (deep 200) "socket" in
  Alcotest.(check bool) "longer than an address" true (String.length long > 200);
  with_server ~sw long (fun () ->
      Alcotest.(check string) "a long path" "echo:ping" (exchange ~sw ~net long));
  let short = Filename.concat (Filename.temp_dir "short" "") "socket" in
  with_server ~sw short (fun () ->
      Alcotest.(check string)
        "a short path" "echo:ping" (exchange ~sw ~net short))

(* A socket that is not there, under a long path or a short one, is
   Not_found; one nobody listens on is a refused connection, as
   Eio.Net.connect reports them. *)
let test_local_errors () =
  Eio_main.run @@ fun env ->
  let net = Eio.Stdenv.net env in
  Eio.Switch.run @@ fun sw ->
  let missing p =
    match
      Eio_net_unix.Local.connect Eio_net_unix.Local.Generic ~sw
        ~net:(net :> [ `Generic ] Eio.Net.ty Eio.Resource.t)
        (Fpath.v p)
    with
    | _ -> Alcotest.failf "connected to %s" p
    | exception Eio.Io (Eio.Fs.E (Eio.Fs.Not_found _), _) -> ()
  in
  missing (Filename.concat (deep 200) "socket");
  missing (Filename.concat (deep 200) "absent/socket");
  missing (Filename.concat (Filename.temp_dir "short" "") "socket");
  let refused p =
    Eio.Switch.run (fun sw -> Eio.Net.close (listen_at ~sw p));
    match
      Eio_net_unix.Local.connect Eio_net_unix.Local.Generic ~sw
        ~net:(net :> [ `Generic ] Eio.Net.ty Eio.Resource.t)
        (Fpath.v p)
    with
    | _ -> Alcotest.failf "connected to %s, which nobody listens on" p
    | exception
        Eio.Io (Eio.Net.E (Eio.Net.Connection_failure (Eio.Net.Refused _)), _)
      ->
        ()
  in
  refused (Filename.concat (deep 200) "socket");
  refused (Filename.concat (Filename.temp_dir "short" "") "socket")

(* A path of [n] bytes under a short temporary directory. *)
let of_length n =
  let dir = Filename.temp_dir "len" "" in
  let pad = n - String.length dir - 1 in
  if pad < 1 then Alcotest.failf "%s is longer than %d bytes" dir n;
  Filename.concat dir (String.make pad 's')

(* A path of max_length bytes binds; one byte more is refused before any
   system call, as every sockaddr_un is. *)
let test_local_max_length () =
  let n = Eio_net_unix.Local.max_length in
  Alcotest.(check bool) "103 or 107" true (n = 103 || n = 107);
  let bind p =
    let s = Unix.socket ~cloexec:true Unix.PF_UNIX Unix.SOCK_STREAM 0 in
    Fun.protect
      ~finally:(fun () -> Unix.close s)
      (fun () ->
        match Unix.bind s (Unix.ADDR_UNIX p) with
        | () ->
            Unix.unlink p;
            Ok ()
        | exception Unix.Unix_error (e, _, _) -> Error e)
  in
  Alcotest.(check bool) "max_length binds" true (bind (of_length n) = Ok ());
  Alcotest.(check bool)
    "one more byte is too long" true
    (bind (of_length (n + 1)) = Error Unix.ENAMETOOLONG)

let kind_perm p =
  let s = Unix.lstat p in
  (s.st_kind, s.st_perm)

(* Local.listen makes the socket's file with [perm]: the stat taken as it
   returns reads [perm] under a process umask of 0o022, which would leave
   0o640 of 0o660. Two modes, so a hard-coded 0o600 fails one of them. The
   process's umask is the one it had, and the socket serves. *)
let test_local_listen_perm () =
  Eio_main.run @@ fun env ->
  let net = Eio.Stdenv.net env in
  let check perm =
    let p = Filename.concat (Filename.temp_dir "perm" "") "s" in
    let before = Unix.umask 0o022 in
    Fun.protect
      ~finally:(fun () -> ignore (Unix.umask before))
      (fun () ->
        Eio.Switch.run @@ fun sw ->
        let listening =
          Eio_net_unix.Local.listen ~sw ~backlog:4 ~perm (Fpath.v p)
        in
        let s = Unix.lstat p in
        Alcotest.(check bool) "a socket" true (s.st_kind = Unix.S_SOCK);
        Alcotest.(check int) (Fmt.str "mode %o" perm) perm s.st_perm;
        Alcotest.(check int) "the umask restored" 0o022 (Unix.umask 0o022);
        Eio.Fiber.both
          (fun () ->
            let flow, _ = Eio.Net.accept ~sw listening in
            Eio.Flow.copy_string "served" flow;
            Eio.Flow.close flow)
          (fun () ->
            let flow =
              Eio_net_unix.Local.connect Eio_net_unix.Local.Generic ~sw
                ~net:(net :> [ `Generic ] Eio.Net.ty Eio.Resource.t)
                (Fpath.v p)
            in
            Alcotest.(check string)
              "served" "served"
              (Eio.Buf_read.parse_exn ~max_size:64 Eio.Buf_read.take_all flow)));
    Alcotest.(check bool) "removed on release" false (Sys.file_exists p)
  in
  check 0o600;
  check 0o660

(* A message read to its peer's end of sending comes with the descriptors
   sent beside it, a pipe's write end here, which the reader then writes
   through; past [max] bytes the read stops, too long. *)
let local_receive ~long () =
  Eio_main.run @@ fun env ->
  let net = Eio.Stdenv.net env in
  let dir = if long then deep 200 else Filename.temp_dir "receive" "" in
  let p = Fpath.v (Filename.concat dir "s") in
  Eio.Switch.run @@ fun sw ->
  let listening = Eio_net_unix.Local.listen ~sw ~backlog:4 ~perm:0o600 p in
  let send message =
    let r, w = Unix.pipe ~cloexec:true () in
    let flow = Eio_net_unix.Local.connect Eio_net_unix.Local.Unix ~sw ~net p in
    let fds = [ Eio_unix.Fd.of_unix ~sw ~close_unix:true w ] in
    Eio_unix.Net.send_msg flow ~fds [ Cstruct.of_string message ];
    Eio.Flow.shutdown flow `Send;
    r
  in
  let receive ~max =
    let flow, _ = Eio.Net.accept ~sw listening in
    Eio_net_unix.Local.receive ~sw ~max_fds:2 ~max flow
  in
  let r = send "a request" in
  (match receive ~max:64 with
  | Ok (message, [ w ]) ->
      Alcotest.(check string) "the message" "a request" message;
      Eio_unix.Fd.use_exn "w" w (fun w ->
          ignore (Unix.write_substring w "x" 0 1 : int));
      let b = Bytes.create 1 in
      ignore (Unix.read r b 0 1 : int);
      Alcotest.(check string) "through the descriptor" "x" (Bytes.to_string b);
      Unix.close r
  | Ok (_, fds) -> Alcotest.failf "%d descriptors" (List.length fds)
  | Error `Too_long -> Alcotest.fail "too long");
  let r = send (String.make 100 'a') in
  (match receive ~max:64 with
  | Error `Too_long -> ()
  | Ok _ -> Alcotest.fail "read past max");
  Unix.close r

(* Whether [raw]'s open file description is blocking, as Eio probes it on a
   fresh wrapper that knows nothing of it ([fcntl(F_GETFL)]). *)
let blocking_now ~sw raw =
  Eio_unix.Fd.is_blocking (Eio_unix.Fd.of_unix ~sw ~close_unix:false raw)

(* Local.write on a descriptor a peer sent writes its bytes whole and leaves
   its open file description's flags as they were: the session that inherits
   a blocking pipe next finds it blocking, as does the one that holds a
   nonblocking one. A write that left O_NONBLOCK set on a blocking pipe is
   red at the flags. *)
let local_write () =
  Eio_main.run @@ fun _ ->
  Eio.Switch.run @@ fun sw ->
  let check ~blocking =
    let r, w = Unix.pipe ~cloexec:true () in
    if not blocking then Unix.set_nonblock w;
    let fd = Eio_unix.Fd.of_unix ~sw ~close_unix:true w in
    Eio_net_unix.Local.write fd "a refusal\n";
    let b = Bytes.create 64 in
    let n = Unix.read r b 0 64 in
    Alcotest.(check string)
      "the bytes, whole" "a refusal\n" (Bytes.sub_string b 0 n);
    Alcotest.(check bool) "the flags as they were" blocking (blocking_now ~sw w);
    Unix.close r
  in
  check ~blocking:true;
  check ~blocking:false

(* Local.read on a descriptor a peer sent reads the bytes written, then 0 at
   the end of file once the write end is closed, and leaves its open file
   description's flags as they were. A read that raised End_of_file at the end
   is red at the 0; one that left O_NONBLOCK set on a blocking pipe is red at
   the flags. *)
let local_read () =
  Eio_main.run @@ fun _ ->
  Eio.Switch.run @@ fun sw ->
  let check ~blocking =
    let r, w = Unix.pipe ~cloexec:true () in
    if not blocking then Unix.set_nonblock r;
    let fd = Eio_unix.Fd.of_unix ~sw ~close_unix:true r in
    ignore (Unix.write_substring w "a frame\n" 0 8 : int);
    let buf = Cstruct.create 64 in
    let n = Eio_net_unix.Local.read fd buf in
    Alcotest.(check string)
      "the bytes written" "a frame\n"
      (Cstruct.to_string ~len:n buf);
    Unix.close w;
    Alcotest.(check int) "0 at the end" 0 (Eio_net_unix.Local.read fd buf);
    Alcotest.(check bool) "the flags as they were" blocking (blocking_now ~sw r)
  in
  check ~blocking:true;
  check ~blocking:false

(* Local.listen binds a path of more than 200 bytes, which no sockaddr_un holds
   (104 bytes on macOS, 108 on Linux), from its directory, as Local.connect
   reaches one: the socket has its mode under a umask that would narrow it,
   serves, and is removed on release. A stale socket at the long path is
   replaced, which needs the connect that finds nobody behind it to go through
   the directory too: one by the address alone is refused ENAMETOOLONG, which
   keeps the name. A datagram socket binds there too. Catches a bind by the
   address alone, which raises ENAMETOOLONG. *)
let test_local_listen_long () =
  Eio_main.run @@ fun env ->
  let net = Eio.Stdenv.net env in
  let dir = deep 200 in
  let p = Filename.concat dir "socket" in
  Alcotest.(check bool) "longer than an address" true (String.length p > 200);
  let before = Unix.umask 0o022 in
  Fun.protect
    ~finally:(fun () -> ignore (Unix.umask before))
    (fun () ->
      Eio.Switch.run @@ fun sw ->
      let listening =
        Eio_net_unix.Local.listen ~sw ~backlog:4 ~perm:0o660 (Fpath.v p)
      in
      Alcotest.(check bool)
        "a socket of mode 660" true
        (match kind_perm p with Unix.S_SOCK, 0o660 -> true | _ -> false);
      Alcotest.(check int) "the umask restored" 0o022 (Unix.umask 0o022);
      Eio.Fiber.both
        (fun () ->
          let flow, _ = Eio.Net.accept ~sw listening in
          Eio.Flow.copy_string "served" flow;
          Eio.Flow.close flow)
        (fun () ->
          let flow =
            Eio_net_unix.Local.connect Eio_net_unix.Local.Generic ~sw
              ~net:(net :> [ `Generic ] Eio.Net.ty Eio.Resource.t)
              (Fpath.v p)
          in
          Alcotest.(check string)
            "served" "served"
            (Eio.Buf_read.parse_exn ~max_size:64 Eio.Buf_read.take_all flow)));
  Alcotest.(check bool) "removed on release" false (Sys.file_exists p);
  Eio.Switch.run (fun sw -> Eio.Net.close (listen_at ~sw p));
  Alcotest.(check bool)
    "a stale socket" true
    (match kind_perm p with Unix.S_SOCK, _ -> true | _ -> false);
  Eio.Switch.run (fun sw ->
      ignore (Eio_net_unix.Local.listen ~sw ~backlog:4 ~perm:0o600 (Fpath.v p));
      Alcotest.(check bool)
        "the stale socket replaced" true
        (match kind_perm p with Unix.S_SOCK, 0o600 -> true | _ -> false));
  let d = Filename.concat dir "datagram" in
  Eio.Switch.run (fun sw ->
      ignore (Eio_net_unix.Local.bind_datagram ~sw ~perm:0o600 (Fpath.v d));
      Alcotest.(check bool)
        "a datagram socket" true
        (match kind_perm d with Unix.S_SOCK, 0o600 -> true | _ -> false))

(* A socket left at the path by a listener that has gone is replaced; a file
   of any other kind is not, and the bind's EADDRINUSE is the Eio.Io error
   Eio.Net.listen would raise, the file untouched. *)
let test_local_receive () = local_receive ~long:false ()
let test_local_receive_long () = local_receive ~long:true ()

let test_local_listen_existing () =
  Eio_main.run @@ fun _env ->
  let dir = Filename.temp_dir "existing" "" in
  let stale = Filename.concat dir "stale" in
  let fd = Unix.socket ~cloexec:true Unix.PF_UNIX Unix.SOCK_STREAM 0 in
  Unix.bind fd (Unix.ADDR_UNIX stale);
  Unix.close fd;
  Eio.Switch.run (fun sw ->
      ignore
        (Eio_net_unix.Local.listen ~sw ~backlog:4 ~perm:0o600 (Fpath.v stale));
      Alcotest.(check bool)
        "the stale socket replaced" true
        (match kind_perm stale with Unix.S_SOCK, 0o600 -> true | _ -> false));
  let file = Filename.concat dir "file" in
  Out_channel.with_open_bin file (fun oc -> output_string oc "kept");
  (match
     Eio.Switch.run (fun sw ->
         Eio_net_unix.Local.listen ~sw ~backlog:4 ~perm:0o600 (Fpath.v file))
   with
  | _ -> Alcotest.failf "bound over the regular file %s" file
  | exception Eio.Io (Eio.Exn.X (Eio_unix.Unix_error (Unix.EADDRINUSE, _, _)), _)
    ->
      ());
  Alcotest.(check string)
    "the file untouched" "kept"
    (In_channel.with_open_bin file In_channel.input_all)

(* A listener that did not take Local.listen's sibling lock is still live: its
   answering connection, not the mere presence of a socket file, decides that
   its name cannot be claimed. The failed claimant leaves it serving. *)
let test_local_listen_active () =
  Eio_main.run @@ fun env ->
  let net = Eio.Stdenv.net env in
  Eio.Switch.run @@ fun sw ->
  let p = Filename.concat (Filename.temp_dir "active" "") "s" in
  with_server ~sw p @@ fun () ->
  (match Eio_net_unix.Local.listen ~sw ~backlog:4 ~perm:0o600 (Fpath.v p) with
  | _ -> Alcotest.fail "replaced a listener that still answers"
  | exception Eio.Io (Eio.Exn.X (Eio_unix.Unix_error (Unix.EADDRINUSE, _, _)), _)
    ->
      ());
  Alcotest.(check string)
    "the first listener still serves" "echo:ping" (exchange ~sw ~net p)

(* A listener whose backlog is full answers no connect at once, and on macOS
   and FreeBSD that connect is refused as a stale socket's is; its lock still
   keeps its name from a second claim. The first listener serves once it
   accepts. *)
let test_local_listen_full_backlog () =
  Eio_main.run @@ fun env ->
  let net = Eio.Stdenv.net env in
  Eio.Switch.run @@ fun sw ->
  let p = Filename.concat (Filename.temp_dir "full" "") "s" in
  let l = Eio_net_unix.Local.listen ~sw ~backlog:1 ~perm:0o600 (Fpath.v p) in
  let rec fill n =
    let s = Unix.socket ~cloexec:true Unix.PF_UNIX Unix.SOCK_STREAM 0 in
    Unix.set_nonblock s;
    match Unix.connect s (Unix.ADDR_UNIX p) with
    | () ->
        Eio.Switch.on_release sw (fun () -> Unix.close s);
        fill (n + 1)
    | exception Unix.Unix_error ((EAGAIN | ECONNREFUSED), _, _) ->
        Unix.close s;
        n
  in
  let queued = fill 0 in
  Alcotest.(check bool) "the backlog takes some" true (queued > 0);
  let id = (Unix.lstat p).st_ino in
  (match
     Eio.Switch.run (fun sw ->
         Eio_net_unix.Local.listen ~sw ~backlog:1 ~perm:0o600 (Fpath.v p))
   with
  | _ -> Alcotest.fail "replaced a listener whose backlog is full"
  | exception Eio.Io (Eio.Exn.X (Eio_unix.Unix_error (Unix.EADDRINUSE, _, _)), _)
    ->
      ());
  Alcotest.(check bool) "the first socket kept" true ((Unix.lstat p).st_ino = id);
  for _ = 1 to queued do
    Eio.Flow.close (fst (Eio.Net.accept ~sw l))
  done;
  Eio.Fiber.both
    (fun () ->
      let flow, _ = Eio.Net.accept ~sw l in
      Eio.Flow.copy_string "first" flow;
      Eio.Flow.close flow)
    (fun () ->
      Alcotest.(check string)
        "the first listener serves" "first"
        (Eio.Buf_read.parse_exn ~max_size:64 Eio.Buf_read.take_all
           (Eio_net_unix.Local.connect Unix ~sw ~net (Fpath.v p))))

(* A symbolic link where the lock goes is refused, not followed: a lock
   opened through it would create its target, a file in another directory.
   The listen fails and binds nothing. *)
let test_local_listen_lock_symlink () =
  Eio_main.run @@ fun _env ->
  let dir = Filename.temp_dir "locklink" "" in
  let target = Filename.concat (Filename.temp_dir "elsewhere" "") "planted" in
  let p = Filename.concat dir "s" in
  Unix.symlink target (p ^ ".lock");
  (match
     Eio.Switch.run (fun sw ->
         Eio_net_unix.Local.listen ~sw ~backlog:1 ~perm:0o600 (Fpath.v p))
   with
  | _ -> Alcotest.fail "took a lock through a symbolic link"
  | exception Eio.Io _ -> ());
  Alcotest.(check bool) "the target not made" false (Sys.file_exists target);
  Alcotest.(check bool) "nothing bound" false (Sys.file_exists p)

(* The sibling lock belongs to the listener, not to its filesystem name. Even
   if somebody removes that name, a second Local.listen cannot claim it while
   the first listener's switch is alive. *)
let test_local_listen_lock_outlives_name () =
  Eio_main.run @@ fun _env ->
  let p = Filename.concat (Filename.temp_dir "locked" "") "s" in
  Eio.Switch.run @@ fun sw ->
  ignore (Eio_net_unix.Local.listen ~sw ~backlog:4 ~perm:0o600 (Fpath.v p));
  Unix.unlink p;
  match Eio_net_unix.Local.listen ~sw ~backlog:4 ~perm:0o600 (Fpath.v p) with
  | _ -> Alcotest.fail "bound a second listener beside the first one's lock"
  | exception Eio.Io (Eio.Exn.X (Eio_unix.Unix_error (Unix.EADDRINUSE, _, _)), _)
    ->
      ()

(* [Local.claim p] names the file whose lock is the listener's claim: once
   that file is renamed away, carrying its locked inode with it, the name is
   free for a second listener. A [claim] that named any other file finds
   nothing to rename (ENOENT), or leaves the lock in place so that the second
   bind is refused with EADDRINUSE. *)
let test_local_claim () =
  Eio_main.run @@ fun _env ->
  Alcotest.(check string)
    "the sibling of the name" "/run/x/s.lock"
    (Fpath.to_string (Eio_net_unix.Local.claim (Fpath.v "/run/x/s")));
  let dir = Fpath.v (Filename.temp_dir "claim" "") in
  let p = Fpath.(dir / "s") in
  Eio.Switch.run @@ fun sw ->
  ignore (Eio_net_unix.Local.listen ~sw ~backlog:4 ~perm:0o600 p);
  Unix.unlink (Fpath.to_string p);
  Unix.rename
    (Fpath.to_string (Eio_net_unix.Local.claim p))
    (Fpath.to_string Fpath.(dir / "held"));
  ignore (Eio_net_unix.Local.listen ~sw ~backlog:4 ~perm:0o600 p)

(* A listener's name stands only once it listens: a peer that connects the
   moment the name appears, as a crowd of waiters woken by its directory's
   change does, is never refused. A listener bound at its name before it
   listens is refused in that window (ECONNREFUSED), which a watcher polling
   from another domain meets over a few hundred binds. Each listener stays up
   until the watcher has connected to it, so every cycle is probed however the
   two domains are scheduled. A connection that a closing listener refuses is
   not one: the watcher reads the cycle's phase before it looks and after it
   connects, and counts a refusal only when both fall between the cycle's
   start and the end of its listening, before its release begins. *)
let test_local_listen_stands_listening () =
  Eio_main.run @@ fun _env ->
  let p = Filename.concat (Filename.temp_dir "stands" "") "s" in
  let cycles = 300 in
  let stop = Atomic.make false and refused = Atomic.make 0 in
  let reached = Atomic.make 0 in
  (* 4 * cycle while it binds and listens, + 1 once it listens, + 2 once its
     release may begin. *)
  let phase = Atomic.make 0 in
  (* The cycle whose listener waits for the watcher, and the resolver that
     releases it. *)
  let waiting = Atomic.make None in
  let counted before after = before / 4 = after / 4 && after mod 4 <= 1 in
  let release cycle ~connected =
    match Atomic.get waiting with
    | Some (c, r) when c = cycle ->
        if Eio.Promise.try_resolve r () && connected then Atomic.incr reached
    | _ -> ()
  in
  (* One connection per cycle, so that no backlog fills. *)
  let watch () =
    let last = ref 0 in
    while not (Atomic.get stop) do
      let before = Atomic.get phase in
      let cycle = before / 4 in
      if cycle <> !last then
        match Unix.lstat p with
        | exception Unix.Unix_error _ -> ()
        | _ -> (
            let fd =
              Unix.socket ~cloexec:true Unix.PF_UNIX Unix.SOCK_STREAM 0
            in
            Unix.set_nonblock fd;
            match Unix.connect fd (Unix.ADDR_UNIX p) with
            | () ->
                last := cycle;
                Unix.close fd;
                release cycle ~connected:true
            | exception Unix.Unix_error (Unix.ECONNREFUSED, _, _) ->
                last := cycle;
                if counted before (Atomic.get phase) then Atomic.incr refused;
                Unix.close fd;
                release cycle ~connected:false
            | exception Unix.Unix_error _ -> Unix.close fd)
    done
  in
  let watcher = Domain.spawn watch in
  Fun.protect
    ~finally:(fun () ->
      Atomic.set stop true;
      Domain.join watcher)
    (fun () ->
      for i = 1 to cycles do
        let watched, r = Eio.Promise.create () in
        Atomic.set waiting (Some (i, r));
        Atomic.set phase (4 * i);
        Eio.Switch.run @@ fun sw ->
        ignore
          (Eio_net_unix.Local.listen ~sw ~backlog:4096 ~perm:0o600 (Fpath.v p));
        Atomic.set phase ((4 * i) + 1);
        Eio.Promise.await watched;
        Atomic.set phase ((4 * i) + 2)
      done);
  Alcotest.(check int)
    "the watcher reached every listener" cycles (Atomic.get reached);
  Alcotest.(check int) "no connection refused" 0 (Atomic.get refused)

(* A symbolic link is not a stale socket. Refusing it leaves both the link and
   its target byte-identical; an unconditional unlink would at least remove the
   link itself. *)
let test_local_listen_symlink () =
  Eio_main.run @@ fun _env ->
  let dir = Filename.temp_dir "symlink" "" in
  let target = Filename.concat dir "sentinel" in
  let p = Filename.concat dir "socket" in
  Out_channel.with_open_bin target (fun oc -> output_string oc "keep me");
  Unix.symlink target p;
  (match
     Eio.Switch.run @@ fun sw ->
     Eio_net_unix.Local.listen ~sw ~backlog:4 ~perm:0o600 (Fpath.v p)
   with
  | _ -> Alcotest.fail "bound over a symbolic link"
  | exception Eio.Io (Eio.Exn.X (Eio_unix.Unix_error (Unix.EADDRINUSE, _, _)), _)
    ->
      ());
  Alcotest.(check bool)
    "the link remains" true
    ((Unix.lstat p).st_kind = Unix.S_LNK);
  Alcotest.(check string)
    "the sentinel remains byte-identical" "keep me"
    (In_channel.with_open_bin target In_channel.input_all)

(* A datagram socket left at the path by a receiver that has gone is replaced
   and the claim's own socket receives what a peer sends; a receiver a peer
   still reaches, a regular file and a symbolic link are refused and kept. *)
let test_local_bind_datagram_existing () =
  Eio_main.run @@ fun _env ->
  let dir = Filename.temp_dir "dgram" "" in
  let send p s =
    let probe = Unix.socket ~cloexec:true Unix.PF_UNIX Unix.SOCK_DGRAM 0 in
    Fun.protect
      ~finally:(fun () -> Unix.close probe)
      (fun () ->
        Unix.connect probe (Unix.ADDR_UNIX p);
        ignore (Unix.write_substring probe s 0 (String.length s) : int))
  in
  let refused p =
    match
      Eio.Switch.run (fun sw ->
          Eio_net_unix.Local.bind_datagram ~sw ~perm:0o600 (Fpath.v p))
    with
    | _ -> Alcotest.failf "bound over %s" p
    | exception
        Eio.Io (Eio.Exn.X (Eio_unix.Unix_error (Unix.EADDRINUSE, _, _)), _) ->
        ()
  in
  let recv holder s =
    let b = Bytes.create (String.length s) in
    let n, _ = Unix.recvfrom holder b 0 (Bytes.length b) [] in
    Alcotest.(check string)
      "the receiver still gets datagrams" s (Bytes.sub_string b 0 n)
  in
  let stale = Filename.concat dir "stale" in
  let fd = Unix.socket ~cloexec:true Unix.PF_UNIX Unix.SOCK_DGRAM 0 in
  Unix.bind fd (Unix.ADDR_UNIX stale);
  Unix.close fd;
  Eio.Switch.run (fun sw ->
      let receiver =
        Eio_net_unix.Local.bind_datagram ~sw ~perm:0o600 (Fpath.v stale)
      in
      Alcotest.(check bool)
        "the stale socket replaced" true
        (match kind_perm stale with Unix.S_SOCK, 0o600 -> true | _ -> false);
      send stale "kept";
      recv receiver "kept";
      Unix.close receiver);
  let live = Filename.concat dir "live" in
  let holder = Unix.socket ~cloexec:true Unix.PF_UNIX Unix.SOCK_DGRAM 0 in
  Unix.bind holder (Unix.ADDR_UNIX live);
  refused live;
  send live "still";
  recv holder "still";
  Unix.close holder;
  let file = Filename.concat dir "file" in
  Out_channel.with_open_bin file (fun oc -> output_string oc "kept");
  refused file;
  Alcotest.(check string)
    "the file untouched" "kept"
    (In_channel.with_open_bin file In_channel.input_all);
  let target = Filename.concat dir "sentinel" in
  let link = Filename.concat dir "link" in
  Out_channel.with_open_bin target (fun oc -> output_string oc "keep me");
  Unix.symlink target link;
  refused link;
  Alcotest.(check bool)
    "the link remains" true
    ((Unix.lstat link).st_kind = Unix.S_LNK);
  Alcotest.(check string)
    "the sentinel remains byte-identical" "keep me"
    (In_channel.with_open_bin target In_channel.input_all)

(* The sibling lock belongs to the bound datagram socket's claim, not to the
   entry alone: a second claim of the name is refused while the first socket's
   switch is alive, even with the entry gone. *)
let test_local_bind_datagram_lock () =
  Eio_main.run @@ fun _env ->
  let p = Filename.concat (Filename.temp_dir "dgramlock" "") "s" in
  Eio.Switch.run @@ fun sw ->
  ignore (Eio_net_unix.Local.bind_datagram ~sw ~perm:0o600 (Fpath.v p));
  Unix.unlink p;
  match Eio_net_unix.Local.bind_datagram ~sw ~perm:0o600 (Fpath.v p) with
  | _ -> Alcotest.fail "bound a second datagram socket beside the first's lock"
  | exception Eio.Io (Eio.Exn.X (Eio_unix.Unix_error (Unix.EADDRINUSE, _, _)), _)
    ->
      ()

(* A datagram's source address is the path its sender was bound to, so a
   receiver names, and replies to, the sender by the path it claimed. *)
let test_local_bind_datagram_address () =
  Eio_main.run @@ fun _env ->
  let dir = Filename.temp_dir "dgramaddr" "" in
  Fun.protect ~finally:(fun () ->
      Array.iter (fun e -> Sys.remove (Filename.concat dir e)) (Sys.readdir dir);
      Sys.rmdir dir)
  @@ fun () ->
  let receiver = Unix.socket ~cloexec:true Unix.PF_UNIX Unix.SOCK_DGRAM 0 in
  Fun.protect ~finally:(fun () -> Unix.close receiver) @@ fun () ->
  let r = Filename.concat dir "r" in
  Unix.bind receiver (Unix.ADDR_UNIX r);
  let p = Filename.concat dir "web.out" in
  Eio.Switch.run @@ fun sw ->
  let sender = Eio_net_unix.Local.bind_datagram ~sw ~perm:0o600 (Fpath.v p) in
  Fun.protect ~finally:(fun () -> Unix.close sender) @@ fun () ->
  let name = function Unix.ADDR_UNIX a -> a | Unix.ADDR_INET _ -> "inet" in
  Alcotest.(check string)
    "the socket's own address" p
    (name (Unix.getsockname sender));
  Unix.connect sender (Unix.ADDR_UNIX r);
  ignore (Unix.write_substring sender "x" 0 1 : int);
  let b = Bytes.create 1 in
  let _, from = Unix.recvfrom receiver b 0 1 [] in
  Alcotest.(check string) "the datagram's source" p (name from)

(* A base name no socket address holds, which no directory makes shorter, is
   refused as ENAMETOOLONG, an Eio.Io error, and leaves nothing at the path,
   no lock file beside it, nor a changed umask. Releasing the switch after
   another file took the socket's path leaves that file. *)
let test_local_listen_errors () =
  Eio_main.run @@ fun _env ->
  let long =
    Filename.concat
      (Filename.temp_dir "name" "")
      (String.make (Eio_net_unix.Local.max_length + 1) 's')
  in
  let before = Unix.umask 0o022 in
  Fun.protect
    ~finally:(fun () -> ignore (Unix.umask before))
    (fun () ->
      (match
         Eio.Switch.run (fun sw ->
             Eio_net_unix.Local.listen ~sw ~backlog:4 ~perm:0o600 (Fpath.v long))
       with
      | _ -> Alcotest.failf "bound %s" long
      | exception
          Eio.Io (Eio.Exn.X (Eio_unix.Unix_error (Unix.ENAMETOOLONG, _, _)), _)
        ->
          ());
      Alcotest.(check bool) "nothing left" false (Sys.file_exists long);
      Alcotest.(check bool)
        "no lock file made" false
        (Sys.file_exists (long ^ ".lock"));
      Alcotest.(check int) "the umask restored" 0o022 (Unix.umask 0o022));
  let p = Filename.concat (Filename.temp_dir "moved" "") "s" in
  Eio.Switch.run (fun sw ->
      ignore (Eio_net_unix.Local.listen ~sw ~backlog:4 ~perm:0o600 (Fpath.v p));
      Unix.unlink p;
      Out_channel.with_open_bin p (fun oc -> output_string oc "another"));
  Alcotest.(check string)
    "another file kept" "another"
    (In_channel.with_open_bin p In_channel.input_all)

let suite =
  ( "local",
    [
      Alcotest.test_case "a local listener's mode, from its creation" `Quick
        test_local_listen_perm;
      Alcotest.test_case "a message and its descriptors" `Quick
        test_local_receive;
      Alcotest.test_case "descriptors through a long socket path" `Quick
        test_local_receive_long;
      Alcotest.test_case "a local listener at a path of any length" `Quick
        test_local_listen_long;
      Alcotest.test_case "a local listener over an existing file" `Quick
        test_local_listen_existing;
      Alcotest.test_case "a live local listener is not displaced" `Quick
        test_local_listen_active;
      Alcotest.test_case "a full local listener is not displaced" `Quick
        test_local_listen_full_backlog;
      Alcotest.test_case "a local listener's lock is no symbolic link" `Quick
        test_local_listen_lock_symlink;
      Alcotest.test_case "the listener lock survives socket renaming" `Quick
        test_local_listen_lock_outlives_name;
      Alcotest.test_case "the file whose lock is a listener's claim" `Quick
        test_local_claim;
      Alcotest.test_case "a local listener's name stands once it listens" `Quick
        test_local_listen_stands_listening;
      Alcotest.test_case "a local listener refuses a symbolic link" `Quick
        test_local_listen_symlink;
      Alcotest.test_case "a datagram socket's claim of an existing name" `Quick
        test_local_bind_datagram_existing;
      Alcotest.test_case "a datagram socket's lock outlives its entry" `Quick
        test_local_bind_datagram_lock;
      Alcotest.test_case "a datagram's source is its sender's path" `Quick
        test_local_bind_datagram_address;
      Alcotest.test_case "a local listener refused, and released" `Quick
        test_local_listen_errors;
      Alcotest.test_case "the longest path an address holds" `Quick
        test_local_max_length;
      Alcotest.test_case "a local socket by a path of any length" `Quick
        test_local_connect;
      Alcotest.test_case "a local socket that is missing or refusing" `Quick
        test_local_errors;
      Alcotest.test_case "a write on a received descriptor" `Quick local_write;
      Alcotest.test_case "a read on a received descriptor" `Quick local_read;
    ] )
