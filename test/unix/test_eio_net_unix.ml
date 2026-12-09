(* A deliberately small batch cap exercises chunking and the final partial
   batch without weakening the ordering assertion. *)
let test_connected_datagram_batch () =
  Eio_main.run @@ fun _env ->
  Eio.Switch.run @@ fun sw ->
  let fa, fb = Unix.socketpair Unix.PF_UNIX Unix.SOCK_DGRAM 0 in
  let a = Eio_net_unix.Frame.of_connected_datagram_fd ~sw ~max_batch:4 fa in
  let b = Eio_net_unix.Frame.of_connected_datagram_fd ~sw fb in
  let payloads = List.init 17 (fun i -> Fmt.str "frame-%02d" i) in
  let got = ref [] in
  Eio.Fiber.both
    (fun () ->
      Eio_net.Frame.send_batch a
        (List.map (fun s -> [ Cstruct.of_string s ]) payloads))
    (fun () ->
      let rec receive acc =
        if List.length acc = List.length payloads then List.rev acc
        else receive (List.rev_append (Eio_net.Frame.recv_batch b) acc)
      in
      got := receive []);
  Alcotest.(check (list string))
    "batched datagrams retain frame boundaries" payloads !got;
  Unix.close fa;
  Unix.close fb

(* A full Darwin datagram socket reports [ENOBUFS], not [EAGAIN], from
   [sendmsg_x]: ordinary backpressure, so back off and retry. Small socket
   buffers make the condition deterministic. *)
let test_connected_datagram_backpressure () =
  Eio_main.run @@ fun _env ->
  Eio.Switch.run @@ fun sw ->
  let fa, fb = Unix.socketpair Unix.PF_UNIX Unix.SOCK_DGRAM 0 in
  Unix.setsockopt_int fa Unix.SO_SNDBUF 65536;
  Unix.setsockopt_int fb Unix.SO_RCVBUF 65536;
  let a = Eio_net_unix.Frame.of_connected_datagram_fd ~sw fa in
  let b = Eio_net_unix.Frame.of_connected_datagram_fd ~sw fb in
  let count = 256 in
  (* Each payload is distinct, so a frame sent twice or overwritten by a later
     one shows. *)
  let payload i =
    (* FreeBSD sends no Unix datagram over 8192 bytes (net.local.dgram.maxdgram),
       whatever SO_SNDBUF says. *)
    Fmt.str "%03d" i ^ String.make 8000 (Char.chr (65 + (i mod 26)))
  in
  let payloads = List.init count payload in
  let frames = List.map (fun p -> [ Cstruct.of_string p ]) payloads in
  let received = ref [] in
  Eio.Fiber.both
    (fun () -> Eio_net.Frame.send_batch a frames)
    (fun () ->
      while List.length !received < count do
        received := List.rev_append (Eio_net.Frame.recv_batch b) !received
      done);
  Alcotest.(check (list string))
    "all backpressured datagrams arrive, in order and intact" payloads
    (List.rev !received);
  Unix.close fa;
  Unix.close fb

(* A send that backpressure parks yields to the receiving fiber, which reads
   into the channel while the outgoing frame is still pending. The frame the
   peer gets is the one sent: a channel whose receive reused the send's scratch
   buffers would transmit the datagram it just received instead. The peer's
   full receive queue forces the interleaving. *)
let test_connected_datagram_send_survives_receive () =
  Eio_main.run @@ fun _env ->
  Eio.Switch.run @@ fun sw ->
  let fa, fb = Unix.socketpair Unix.PF_UNIX Unix.SOCK_DGRAM 0 in
  Fun.protect
    ~finally:(fun () ->
      Unix.close fa;
      Unix.close fb)
    (fun () ->
      ignore (Unix.send_substring fb "inbound" 0 7 []);
      Unix.set_nonblock fa;
      (* The parked frame is as long as each filler, so the datagram that
         found the queue full could not fit either. *)
      let outbound = String.make 512 'o' and filler = String.make 512 'f' in
      let rec fill n =
        match Unix.send_substring fa filler 0 (String.length filler) [] with
        | _ -> fill (n + 1)
        | exception
            Unix.Unix_error
              ((Unix.EAGAIN | Unix.EWOULDBLOCK | Unix.ENOBUFS), _, _) ->
            n
      in
      let fillers = fill 0 in
      let a = Eio_net_unix.Frame.of_connected_datagram_fd ~sw fa in
      let peer = Eio_unix.Net.import_socket_datagram ~sw ~close_unix:false fb in
      let buf = Cstruct.create 1024 in
      Eio.Fiber.both
        (fun () ->
          Eio_net.Frame.send_batch a [ [ Cstruct.of_string outbound ] ])
        (fun () ->
          Alcotest.(check (list string))
            "the channel receives the peer's datagram" [ "inbound" ]
            (Eio_net.Frame.recv_batch a);
          for _ = 1 to fillers do
            ignore (Eio.Net.recv peer buf)
          done;
          let _, n = Eio.Net.recv peer buf in
          Alcotest.(check string)
            "the parked send delivers its own frame" outbound
            (Cstruct.to_string ~len:n buf)))

(* Each end sends while it receives, as a packet channel is used: a frame
   waiting to go out is not overwritten by one coming in. *)
let test_connected_datagram_duplex () =
  Eio_main.run @@ fun _env ->
  Eio.Switch.run @@ fun sw ->
  let fa, fb = Unix.socketpair Unix.PF_UNIX Unix.SOCK_DGRAM 0 in
  List.iter
    (fun fd ->
      Unix.setsockopt_int fd Unix.SO_SNDBUF 65536;
      Unix.setsockopt_int fd Unix.SO_RCVBUF 65536)
    [ fa; fb ];
  let a = Eio_net_unix.Frame.of_connected_datagram_fd ~sw ~max_batch:1 fa in
  let b = Eio_net_unix.Frame.of_connected_datagram_fd ~sw ~max_batch:1 fb in
  let count = 200 in
  let payloads side =
    List.init count (fun i -> Fmt.str "%s-%03d%s" side i (String.make 8000 '.'))
  in
  let run self side =
    let got = ref [] in
    Eio.Fiber.both
      (fun () ->
        Eio_net.Frame.send_batch self
          (List.map (fun p -> [ Cstruct.of_string p ]) (payloads side)))
      (fun () ->
        while List.length !got < count do
          got := List.rev_append (Eio_net.Frame.recv_batch self) !got
        done);
    List.rev !got
  in
  let from_b = ref [] and from_a = ref [] in
  Eio.Fiber.both (fun () -> from_b := run a "a") (fun () -> from_a := run b "b");
  Alcotest.(check (list string)) "a receives what b sent" (payloads "b") !from_b;
  Alcotest.(check (list string)) "b receives what a sent" (payloads "a") !from_a;
  Unix.close fa;
  Unix.close fb

(* Two fibers send batches on one channel at once while the socket pushes
   back: each frame arrives once and intact, each fiber's in its order. *)
let test_connected_datagram_concurrent_senders () =
  Eio_main.run @@ fun _env ->
  Eio.Switch.run @@ fun sw ->
  let fa, fb = Unix.socketpair Unix.PF_UNIX Unix.SOCK_DGRAM 0 in
  Unix.setsockopt_int fa Unix.SO_SNDBUF 65536;
  Unix.setsockopt_int fb Unix.SO_RCVBUF 65536;
  let a = Eio_net_unix.Frame.of_connected_datagram_fd ~sw ~max_batch:4 fa in
  let b = Eio_net_unix.Frame.of_connected_datagram_fd ~sw fb in
  let count = 100 in
  let payloads side =
    List.init count (fun i -> Fmt.str "%s-%03d%s" side i (String.make 8000 '.'))
  in
  let send side () =
    Eio_net.Frame.send_batch a
      (List.map (fun p -> [ Cstruct.of_string p ]) (payloads side))
  in
  let got = ref [] in
  Eio.Fiber.all
    [
      send "x";
      send "y";
      (fun () ->
        while List.length !got < 2 * count do
          got := List.rev_append (Eio_net.Frame.recv_batch b) !got
        done);
    ];
  let from side =
    List.filter (fun p -> String.starts_with ~prefix:side p) (List.rev !got)
  in
  Alcotest.(check (list string)) "x's frames" (payloads "x") (from "x-");
  Alcotest.(check (list string)) "y's frames" (payloads "y") (from "y-");
  Unix.close fa;
  Unix.close fb

(* A send the system refuses, to a peer that has closed its end, is an
   [Eio.Io] error, as Eio's own sockets raise it. *)
let test_connected_datagram_send_refused () =
  Eio_main.run @@ fun _env ->
  Eio.Switch.run @@ fun sw ->
  let fa, fb = Unix.socketpair Unix.PF_UNIX Unix.SOCK_DGRAM 0 in
  let a = Eio_net_unix.Frame.of_connected_datagram_fd ~sw fa in
  Unix.close fb;
  (match Eio_net.Frame.send a [ Cstruct.of_string "to no one" ] with
  | () -> Alcotest.fail "a send to a closed peer went through"
  | exception Eio.Io _ -> ());
  Unix.close fa

(* A datagram too large for the socket's send buffer is refused with
   EMSGSIZE (send(2)), which no wait for room changes: the send raises it
   instead of waiting for ever. *)
let test_connected_datagram_send_too_large () =
  Eio_main.run @@ fun _env ->
  Eio.Switch.run @@ fun sw ->
  let fa, fb = Unix.socketpair Unix.PF_UNIX Unix.SOCK_DGRAM 0 in
  Unix.setsockopt_int fa Unix.SO_SNDBUF 1024;
  let a = Eio_net_unix.Frame.of_connected_datagram_fd ~sw fa in
  (match Eio_net.Frame.send a [ Cstruct.of_string (String.make 60000 'x') ] with
  | () -> Alcotest.fail "a datagram larger than the send buffer went through"
  | exception Eio.Io (Eio.Exn.X (Eio_unix.Unix_error (EMSGSIZE, _, _)), _) -> ());
  Unix.close fa;
  Unix.close fb

(* A channel is usable until its switch finishes: a send after that raises
   the error Eio raises for a closed descriptor, as a receive does, and
   nothing reaches the peer. *)
let test_connected_datagram_send_after_switch () =
  Eio_main.run @@ fun _env ->
  let fa, fb = Unix.socketpair Unix.PF_UNIX Unix.SOCK_DGRAM 0 in
  let a =
    Eio.Switch.run @@ fun sw ->
    Eio_net_unix.Frame.of_connected_datagram_fd ~sw fa
  in
  let closed f =
    match f () with
    | _ -> false
    | exception Invalid_argument m ->
        String.ends_with ~suffix:"file descriptor used after calling close!" m
  in
  Alcotest.(check bool)
    "a receive raises" true
    (closed (fun () -> Eio_net.Frame.recv a));
  Alcotest.(check bool)
    "a send raises" true
    (closed (fun () ->
         Eio_net.Frame.send a [ Cstruct.of_string "after-switch" ]));
  Unix.set_nonblock fb;
  (match Unix.recv fb (Bytes.create 64) 0 64 [] with
  | n -> Alcotest.failf "the peer received %d bytes" n
  | exception Unix.Unix_error ((EAGAIN | EWOULDBLOCK), _, _) -> ());
  Unix.close fa;
  Unix.close fb

(* A write the system refuses is an [Eio.Io] error: the read end of a pipe
   takes no write (EBADF). *)
let test_offload_write_refused () =
  Eio_main.run @@ fun _env ->
  Eio.Switch.run @@ fun sw ->
  let r, w = Unix.pipe ~cloexec:true () in
  let fd = Eio_unix.Fd.of_unix ~sw ~blocking:false ~close_unix:true r in
  Unix.close w;
  match
    Eio_net_unix.Stream.offload_single_write fd [ Cstruct.of_string "x" ]
  with
  | _ -> Alcotest.fail "a write to the read end of a pipe went through"
  | exception Eio.Io _ -> ()

(* A write of 256 empty buffers and then a payload writes the payload: a
   call passes at most 256 iovecs, and an empty buffer takes none of them. *)
let test_offload_write_skips_empty_buffers () =
  Eio_main.run @@ fun _env ->
  Eio.Switch.run @@ fun sw ->
  let a, b = Unix.socketpair ~cloexec:true Unix.PF_UNIX Unix.SOCK_STREAM 0 in
  Unix.set_nonblock a;
  let fd = Eio_unix.Fd.of_unix ~sw ~blocking:false ~close_unix:true a in
  let bufs =
    List.init 256 (fun _ -> Cstruct.empty) @ [ Cstruct.of_string "payload" ]
  in
  Alcotest.(check int)
    "the payload is written" 7
    (Eio_net_unix.Stream.offload_single_write fd bufs);
  Alcotest.(check int)
    "empty buffers alone write nothing" 0
    (Eio_net_unix.Stream.offload_single_write fd [ Cstruct.empty ]);
  let got = Bytes.create 16 in
  let n = Unix.read b got 0 16 in
  Alcotest.(check string)
    "the peer reads it" "payload" (Bytes.sub_string got 0 n);
  Unix.close b

(* A call reads no further into its buffers than the 256 it passes, so a
   partial write costs the same whatever follows: here the list never ends,
   and the call writes 256 one-byte buffers of it. *)
let test_offload_write_reads_a_bounded_prefix () =
  Eio_main.run @@ fun _env ->
  Eio.Switch.run @@ fun sw ->
  let a, b = Unix.socketpair ~cloexec:true Unix.PF_UNIX Unix.SOCK_STREAM 0 in
  Unix.set_nonblock a;
  let fd = Eio_unix.Fd.of_unix ~sw ~blocking:false ~close_unix:true a in
  let rec endless = Cstruct.empty :: Cstruct.of_string "x" :: endless in
  Alcotest.(check int)
    "256 bytes are written" 256
    (Eio_net_unix.Stream.offload_single_write fd endless);
  Unix.close b

(* A connected UDP socket holds a datagram from its peer and the error an
   ICMP port unreachable left when the peer had gone. A batch that receives
   the datagram and then meets the error returns the datagram, and the next
   receive reports the error: neither is lost, in whichever order the system
   reports them. Each receive waits for the socket to be readable, which the
   datagram and the error each make it. *)
let test_connected_datagram_error_after_a_datagram () =
  if not (Loopback.ipv4 ()) then Alcotest.skip ();
  Eio_main.run @@ fun _env ->
  Eio.Switch.run @@ fun sw ->
  let socket () =
    let fd = Unix.socket ~cloexec:true Unix.PF_INET Unix.SOCK_DGRAM 0 in
    Unix.bind fd (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
    fd
  in
  let fa = socket () and fb = socket () in
  Unix.connect fa (Unix.getsockname fb);
  Unix.connect fb (Unix.getsockname fa);
  let a = Eio_net_unix.Frame.of_connected_datagram_fd ~sw fa in
  ignore (Unix.send_substring fb "kept" 0 4 [] : int);
  Unix.close fb;
  ignore (Unix.send_substring fa "lost" 0 4 [] : int);
  let receive () =
    match Eio_net.Frame.recv_batch a with
    | frames -> frames
    | exception Eio.Io (Eio.Net.E (Connection_failure (Refused _)), _) ->
        [ "refused" ]
  in
  let first = receive () in
  let second = receive () in
  Alcotest.(check (list string))
    "the datagram and the error, in either order" [ "kept"; "refused" ]
    (List.sort String.compare (first @ second));
  Unix.close fa

(* A datagram longer than [max_length] is refused, as [Datagram.of_socket]
   refuses it, not delivered cut short as if it were whole. *)
let test_connected_datagram_oversized () =
  Eio_main.run @@ fun _env ->
  Eio.Switch.run @@ fun sw ->
  let fa, fb = Unix.socketpair Unix.PF_UNIX Unix.SOCK_DGRAM 0 in
  let a = Eio_net_unix.Frame.of_connected_datagram_fd ~sw fa in
  let b = Eio_net_unix.Frame.of_connected_datagram_fd ~sw ~max_length:8 fb in
  let refused f =
    match f () with
    | _ -> false
    | exception
        Eio.Io (Eio.Exn.X (Eio_net.Datagram.Too_long { max_length = 8 }), _) ->
        true
  in
  Eio_net.Frame.send a [ Cstruct.of_string "123456789" ];
  Alcotest.(check bool)
    "recv refuses it" true
    (refused (fun () -> Eio_net.Frame.recv b));
  Eio_net.Frame.send a [ Cstruct.of_string "123456789" ];
  Alcotest.(check bool)
    "recv_batch refuses it" true
    (refused (fun () -> Eio_net.Frame.recv_batch b));
  Eio_net.Frame.send a [ Cstruct.of_string "123456789" ];
  Alcotest.(check bool)
    "recv_slice refuses it" true
    (refused (fun () -> Eio_net.Frame.recv_slice b));
  Eio_net.Frame.send a [ Cstruct.of_string "12345678" ];
  Alcotest.(check (list string))
    "the channel stays usable" [ "12345678" ]
    (Eio_net.Frame.recv_batch b);
  Eio_net.Frame.send a [ Cstruct.of_string "1234" ];
  Alcotest.(check string)
    "a slice of the next frame" "1234"
    (Bytesrw.Bytes.Slice.to_string (Eio_net.Frame.recv_slice b));
  Unix.close fa;
  Unix.close fb

(* A frame longer than [max_length] is refused before it is sent, with the
   error a receive raises for one, and the channel stays usable. *)
let test_connected_datagram_oversized_send () =
  Eio_main.run @@ fun _env ->
  Eio.Switch.run @@ fun sw ->
  let fa, fb = Unix.socketpair Unix.PF_UNIX Unix.SOCK_DGRAM 0 in
  let a = Eio_net_unix.Frame.of_connected_datagram_fd ~sw ~max_length:8 fa in
  let b = Eio_net_unix.Frame.of_connected_datagram_fd ~sw fb in
  (match Eio_net.Frame.send a [ Cstruct.of_string "123456789" ] with
  | () -> Alcotest.fail "sent a 9-byte frame at max_length 8"
  | exception
      Eio.Io (Eio.Exn.X (Eio_net.Datagram.Too_long { max_length = 8 }), _) ->
      ());
  Eio_net.Frame.send a [ Cstruct.of_string "12345678" ];
  Alcotest.(check string)
    "the channel stays usable" "12345678" (Eio_net.Frame.recv b);
  Unix.close fa;
  Unix.close fb

let test_connected_datagram_rejects_excessive_batch () =
  Eio_main.run @@ fun _env ->
  Eio.Switch.run @@ fun sw ->
  let fa, fb = Unix.socketpair Unix.PF_UNIX Unix.SOCK_DGRAM 0 in
  Fun.protect
    ~finally:(fun () ->
      Unix.close fa;
      Unix.close fb)
    (fun () ->
      Alcotest.check_raises "bounded native batch"
        (Invalid_argument
           "Eio_net_unix.Frame.of_connected_datagram_fd: max_batch is 65, must \
            be at most 64") (fun () ->
          ignore
            (Eio_net_unix.Frame.of_connected_datagram_fd ~sw ~max_batch:65 fa)))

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

(* A server at [path] answering each connection with what it read, prefixed
   with [name]; [accepted] counts its connections. A peer that leaves before
   the answer, as a probe does, ends its connection alone. *)
let with_server ?(name = "echo") ?(accepted = ref 0) ~sw path f =
  let listening = listen_at ~sw path in
  Eio.Fiber.fork_daemon ~sw (fun () ->
      let rec serve () =
        let flow, _ = Eio.Net.accept ~sw listening in
        incr accepted;
        (try
           let got =
             Eio.Buf_read.parse_exn ~max_size:4096 Eio.Buf_read.take_all flow
           in
           Eio.Flow.copy_string (name ^ ":" ^ got) flow
         with End_of_file | Eio.Io _ -> ());
        (try Eio.Flow.close flow with Eio.Io _ -> ());
        serve ()
      in
      serve ());
  f ()

let ping flow =
  Eio.Flow.copy_string "ping" flow;
  Eio.Flow.shutdown flow `Send;
  Eio.Buf_read.parse_exn ~max_size:4096 Eio.Buf_read.take_all flow

let exchange ~sw ~net path = ping (Eio.Net.connect ~sw net (`Unix path))
let exchange_at ~sw ~net path = ping (Eio_net_unix.Local.connect ~sw ~net path)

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
   on Linux), reached from the directory that holds it, and a short one, reached
   through the network and by Local, by its address. *)
let test_local_connect () =
  Eio_main.run @@ fun env ->
  let net = Eio.Stdenv.net env in
  Eio.Switch.run @@ fun sw ->
  let long = Filename.concat (deep 200) "socket" in
  Alcotest.(check bool) "longer than an address" true (String.length long > 200);
  with_server ~sw long (fun () ->
      Alcotest.(check string)
        "a long path" "echo:ping"
        (exchange_at ~sw ~net (Fpath.v long)));
  let short = Filename.concat (Filename.temp_dir "short" "") "socket" in
  with_server ~sw short (fun () ->
      Alcotest.(check string)
        "a short path" "echo:ping" (exchange ~sw ~net short);
      Alcotest.(check string)
        "a short path, by Local" "echo:ping"
        (exchange_at ~sw ~net (Fpath.v short)))

(* A socket's name that is a symbolic link is refused, under a short path as
   under a long one: the link is checked before the connect follows it. The
   server it leads to accepts nothing. *)
let test_local_connect_symlink () =
  Eio_main.run @@ fun env ->
  let net = Eio.Stdenv.net env in
  Eio.Switch.run @@ fun sw ->
  let socket = Filename.concat (Filename.temp_dir "target" "") "socket" in
  let accepted = ref 0 in
  with_server ~accepted ~sw socket (fun () ->
      List.iter
        (fun dir ->
          let link = Filename.concat dir "link" in
          Unix.symlink socket link;
          match Eio_net_unix.Local.connect ~sw ~net (Fpath.v link) with
          | _ -> Alcotest.failf "connected through the symbolic link %s" link
          | exception Eio.Io (Eio.Fs.E Eio.Fs.Symlink, _) -> ())
        [ Filename.temp_dir "short" ""; deep 200 ];
      Eio.Fiber.yield ();
      Alcotest.(check int) "the server accepted nothing" 0 !accepted)

(* A path an address holds is connected by that address, so the caller needs
   only to search the directory that holds the socket, not to read it. *)
let test_local_connect_search_only () =
  Eio_main.run @@ fun env ->
  let net = Eio.Stdenv.net env in
  Eio.Switch.run @@ fun sw ->
  let dir = Filename.temp_dir "search" "" in
  let socket = Filename.concat dir "socket" in
  with_server ~sw socket (fun () ->
      Unix.chmod dir 0o100;
      Fun.protect
        ~finally:(fun () -> Unix.chmod dir 0o700)
        (fun () ->
          Alcotest.(check string)
            "a socket in a directory searched, not read" "echo:ping"
            (exchange_at ~sw ~net (Fpath.v socket))))

(* A socket that is not there, under a long path or a short one, is
   Not_found; one nobody listens on is a refused connection, as
   Eio.Net.connect reports them. *)
let test_local_errors () =
  Eio_main.run @@ fun env ->
  let net = Eio.Stdenv.net env in
  Eio.Switch.run @@ fun sw ->
  let missing f p =
    match f p with
    | _ -> Alcotest.failf "connected to %s" p
    | exception Eio.Io (Eio.Fs.E (Eio.Fs.Not_found _), _) -> ()
  in
  let connect p = Eio.Net.connect ~sw net (`Unix p) in
  let local p = Eio_net_unix.Local.connect ~sw ~net (Fpath.v p) in
  missing local (Filename.concat (deep 200) "socket");
  missing local (Filename.concat (deep 200) "absent/socket");
  missing connect (Filename.concat (Filename.temp_dir "short" "") "socket");
  missing local (Filename.concat (Filename.temp_dir "short" "") "socket");
  let refused f p =
    Eio.Switch.run (fun sw -> Eio.Net.close (listen_at ~sw p));
    match f p with
    | _ -> Alcotest.failf "connected to %s, which nobody listens on" p
    | exception
        Eio.Io (Eio.Net.E (Eio.Net.Connection_failure (Eio.Net.Refused _)), _)
      ->
        ()
  in
  refused local (Filename.concat (deep 200) "socket");
  refused connect (Filename.concat (Filename.temp_dir "short" "") "socket");
  refused local (Filename.concat (Filename.temp_dir "short" "") "socket")

(* A path of [n] bytes under a short temporary directory. *)
let of_length n =
  let dir = Filename.temp_dir "len" "" in
  let pad = n - String.length dir - 1 in
  if pad < 1 then Alcotest.failf "%s is longer than %d bytes" dir n;
  Filename.concat dir (String.make pad 's')

(* A path of max_path_length bytes binds; one byte more is refused before any
   system call, as every sockaddr_un is. *)
let test_local_max_path_length () =
  let n = Eio_net_unix.Local.max_path_length in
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
  Alcotest.(check bool) "max_path_length binds" true (bind (of_length n) = Ok ());
  Alcotest.(check bool)
    "one more byte is too long" true
    (bind (of_length (n + 1)) = Error Unix.ENAMETOOLONG)

let kind_perm p =
  let s = Unix.lstat p in
  (s.st_kind, s.st_perm)

let file_id p =
  let s = Unix.lstat p in
  (s.st_dev, s.st_ino)

let listen ?replace ~sw ~net ?(perm = 0o600) p =
  Eio_net_unix.Local.listen ?replace ~sw ~net ~backlog:4 ~perm (Fpath.v p)

(* Local.listen makes the socket's file with [perm]: the stat taken as it
   returns reads [perm] under a process umask of 0o022, which would leave
   0o640 of 0o660. Two modes, so a hard-coded 0o600 fails one of them. The
   process's umask is the one it had, the socket serves, and the directory
   holds the socket and its lock alone, which only its owner may open. *)
let test_local_listen_perm () =
  Eio_main.run @@ fun env ->
  let net = Eio.Stdenv.net env in
  let check perm =
    let dir = Filename.temp_dir "perm" "" in
    let p = Filename.concat dir "s" in
    let before = Unix.umask 0o022 in
    Fun.protect
      ~finally:(fun () -> ignore (Unix.umask before))
      (fun () ->
        Eio.Switch.run @@ fun sw ->
        let listening = listen ~sw ~net ~perm p in
        let s = Unix.lstat p in
        Alcotest.(check bool) "a socket" true (s.st_kind = Unix.S_SOCK);
        Alcotest.(check int) (Fmt.str "mode %o" perm) perm s.st_perm;
        Alcotest.(check int) "the umask unchanged" 0o022 (Unix.umask 0o022);
        Alcotest.(check (array string))
          "the socket and its lock alone" [| "s"; "s.lock" |]
          (let a = Sys.readdir dir in
           Array.sort compare a;
           a);
        Alcotest.(check bool)
          "a regular lock of mode 600" true
          (match kind_perm (p ^ ".lock") with
          | Unix.S_REG, 0o600 -> true
          | _ -> false);
        Eio.Fiber.both
          (fun () ->
            let flow, _ = Eio.Net.accept ~sw listening in
            Eio.Flow.copy_string "served" flow;
            Eio.Flow.close flow)
          (fun () ->
            let flow = Eio.Net.connect ~sw net (`Unix p) in
            Alcotest.(check string)
              "served" "served"
              (Eio.Buf_read.parse_exn ~max_size:64 Eio.Buf_read.take_all flow)));
    Alcotest.(check bool) "removed on release" false (Sys.file_exists p)
  in
  check 0o600;
  check 0o660

(* A message read to its peer's end of sending comes with the descriptors
   sent beside it, a pipe's write end here, which the reader then writes
   through; past [max] bytes the read stops, too long. [connect] makes the
   sender's connection. *)
let local_receive ~dir ~connect () =
  Eio_main.run @@ fun env ->
  let net = Eio.Stdenv.net env in
  let p = Filename.concat (dir ()) "s" in
  Eio.Switch.run @@ fun sw ->
  let listening = listen ~sw ~net p in
  let send message =
    let r, w = Unix.pipe ~cloexec:true () in
    let flow = connect ~sw ~net p in
    let fds = [ Eio_unix.Fd.of_unix ~sw ~close_unix:true w ] in
    Eio_unix.Net.send_msg flow ~fds [ Cstruct.of_string message ];
    Eio.Flow.shutdown flow `Send;
    r
  in
  let receive ~max_length =
    let flow, _ = Eio.Net.accept ~sw listening in
    Eio_net_unix.Local.receive ~sw ~max_fds:2 ~max_length flow
  in
  let r = send "a request" in
  (match receive ~max_length:64 with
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
  (match receive ~max_length:64 with
  | Error `Too_long -> ()
  | Ok _ -> Alcotest.fail "read past max");
  Unix.close r

let test_local_receive =
  local_receive
    ~dir:(fun () -> Filename.temp_dir "receive" "")
    ~connect:(fun ~sw ~net p ->
      (Eio.Net.connect ~sw net (`Unix p)
        :> Eio_unix.Net.stream_socket_ty Eio.Resource.t))

(* A connection [Local.connect] makes to a path no address holds passes
   descriptors too. *)
let test_local_receive_long =
  local_receive
    ~dir:(fun () -> deep 200)
    ~connect:(fun ~sw ~net p ->
      (Eio_net_unix.Local.connect ~sw ~net (Fpath.v p)
        :> Eio_unix.Net.stream_socket_ty Eio.Resource.t))

(* A listener reports the path it was given, not the name it was bound by in
   its private directory: a client connects to the address it reports. *)
let test_local_listening_addr () =
  Eio_main.run @@ fun env ->
  let net = Eio.Stdenv.net env in
  let p = Filename.concat (Filename.temp_dir "addr" "") "s" in
  Eio.Switch.run @@ fun sw ->
  let listening = listen ~sw ~net p in
  let addr = Eio.Net.listening_addr listening in
  Alcotest.(check string)
    "the path given" ("unix:" ^ p)
    (Fmt.str "%a" Eio.Net.Sockaddr.pp addr);
  Eio.Fiber.both
    (fun () ->
      let flow, _ = Eio.Net.accept ~sw listening in
      Eio.Flow.copy_string "here" flow;
      Eio.Flow.close flow)
    (fun () ->
      let flow = Eio.Net.connect ~sw net addr in
      Alcotest.(check string)
        "served at that address" "here"
        (Eio.Buf_read.parse_exn ~max_size:64 Eio.Buf_read.take_all flow))

let address_in_use f =
  match f () with
  | _ -> Alcotest.fail "bound over an existing file"
  | exception Eio.Io (Eio.Exn.X (Eio_unix.Unix_error (Unix.EADDRINUSE, _, _)), _)
    ->
      ()

let bind_datagram ?replace ~sw ?(perm = 0o600) p =
  Eio_net_unix.Local.bind_datagram ?replace ~sw ~perm (Fpath.v p)

(* A datagram socket bound by Local.bind_datagram is bound at its path, with
   [perm], so the source a receiver reads is a path it can answer, and its
   release removes the path. *)
let test_local_bind_datagram () =
  Eio_main.run @@ fun _env ->
  let dir = Filename.temp_dir "datagram" "" in
  let pa = Filename.concat dir "a" and pb = Filename.concat dir "b" in
  let recv sock =
    let buf = Cstruct.create 64 in
    let src, n = Eio.Net.recv sock buf in
    (src, Cstruct.to_string ~len:n buf)
  in
  Eio.Switch.run (fun sw ->
      let a = bind_datagram ~sw pa and b = bind_datagram ~sw ~perm:0o660 pb in
      Alcotest.(check bool)
        "a socket with its mode" true
        (match kind_perm pb with Unix.S_SOCK, 0o660 -> true | _ -> false);
      Eio.Net.send a ~dst:(`Unix pb) [ Cstruct.of_string "ping" ];
      let src, got = recv b in
      Alcotest.(check string) "received" "ping" got;
      Alcotest.(check string)
        "from the sender's path" ("unix:" ^ pa)
        (Fmt.str "%a" Eio.Net.Sockaddr.pp src);
      Eio.Net.send b ~dst:src [ Cstruct.of_string "pong" ];
      Alcotest.(check string) "answered" "pong" (snd (recv a)));
  Alcotest.(check bool) "removed on release" false (Sys.file_exists pa)

(* A datagram socket's name is claimed as a listener's is: a second bind
   fails while the first lives, a socket nobody is bound to is replaced only
   when the caller asks for it, a file of any other kind never, and a path
   no address holds is refused. *)
let test_local_bind_datagram_claim () =
  Eio_main.run @@ fun _env ->
  let dir = Filename.temp_dir "claimed" "" in
  let p = Filename.concat dir "s" in
  Eio.Switch.run (fun sw ->
      ignore (bind_datagram ~sw p);
      address_in_use (fun () ->
          Eio.Switch.run (fun sw -> bind_datagram ~replace:true ~sw p)));
  let stale = Filename.concat dir "stale" in
  let fd = Unix.socket ~cloexec:true Unix.PF_UNIX Unix.SOCK_DGRAM 0 in
  Unix.bind fd (Unix.ADDR_UNIX stale);
  Unix.close fd;
  address_in_use (fun () -> Eio.Switch.run (fun sw -> bind_datagram ~sw stale));
  Eio.Switch.run (fun sw -> ignore (bind_datagram ~replace:true ~sw stale));
  let file = Filename.concat dir "file" in
  Out_channel.with_open_bin file (fun oc -> output_string oc "data");
  address_in_use (fun () ->
      Eio.Switch.run (fun sw -> bind_datagram ~replace:true ~sw file));
  match
    Eio.Switch.run (fun sw ->
        bind_datagram ~sw (of_length (Eio_net_unix.Local.max_path_length + 1)))
  with
  | _ -> Alcotest.fail "bound a path no address holds"
  | exception
      Eio.Io (Eio.Exn.X (Eio_unix.Unix_error (Unix.ENAMETOOLONG, _, _)), _) ->
      ()

(* A socket nobody listens on is replaced only when the caller asks for it:
   otherwise the listen fails with the EADDRINUSE Eio.Net.listen would raise,
   the socket untouched. A live listener keeps its socket and its clients,
   and a file of any other kind is never replaced. Each claim leaves its lock
   file. *)
let test_local_listen_existing () =
  Eio_main.run @@ fun env ->
  let net = Eio.Stdenv.net env in
  let dir = Filename.temp_dir "existing" "" in
  let stale = Filename.concat dir "stale" in
  let fd = Unix.socket ~cloexec:true Unix.PF_UNIX Unix.SOCK_STREAM 0 in
  Unix.bind fd (Unix.ADDR_UNIX stale);
  Unix.close fd;
  let id = file_id stale in
  address_in_use (fun () -> Eio.Switch.run (fun sw -> listen ~sw ~net stale));
  Alcotest.(check bool) "the stale socket kept" true (file_id stale = id);
  Eio.Switch.run (fun sw ->
      ignore (listen ~replace:true ~sw ~net stale);
      Alcotest.(check bool)
        "the stale socket replaced when asked" true
        (match kind_perm stale with Unix.S_SOCK, 0o600 -> true | _ -> false));
  let live = Filename.concat dir "live" in
  Eio.Switch.run (fun sw ->
      with_server ~name:"first" ~sw live (fun () ->
          address_in_use (fun () ->
              Eio.Switch.run (fun sw -> listen ~sw ~net live));
          Alcotest.(check string)
            "the first listener keeps its clients" "first:ping"
            (exchange ~sw ~net live)));
  let file = Filename.concat dir "file" in
  Out_channel.with_open_bin file (fun oc -> output_string oc "kept");
  address_in_use (fun () ->
      Eio.Switch.run (fun sw -> listen ~replace:true ~sw ~net file));
  Alcotest.(check string)
    "the file untouched" "kept"
    (In_channel.with_open_bin file In_channel.input_all);
  Alcotest.(check (array string))
    "nothing else left"
    [| "file"; "file.lock"; "live"; "live.lock"; "stale.lock" |]
    (let a = Sys.readdir dir in
     Array.sort compare a;
     a)

(* A listener that did not take Local.listen's lock is still live: its
   answering connection, not the mere presence of a socket file, decides that
   its name cannot be claimed, even by a caller that asks to replace a socket.
   The failed claimant leaves it serving. An unconditional replace takes its
   name. *)
let test_local_listen_active () =
  Eio_main.run @@ fun env ->
  let net = Eio.Stdenv.net env in
  Eio.Switch.run @@ fun sw ->
  let p = Filename.concat (Filename.temp_dir "active" "") "s" in
  with_server ~sw p @@ fun () ->
  (match Eio.Switch.run (fun sw -> listen ~replace:true ~sw ~net p) with
  | _ -> Alcotest.fail "replaced a listener that still answers"
  | exception Eio.Io (Eio.Exn.X (Eio_unix.Unix_error (Unix.EADDRINUSE, _, _)), _)
    ->
      ());
  Alcotest.(check string)
    "the first listener still serves" "echo:ping" (exchange ~sw ~net p)

(* A listener of Local.listen whose backlog is full answers no connect at
   once, and on macOS and FreeBSD that connect is refused as a stale socket's
   is; its lock still keeps its name from a claim that asks to replace it. The
   first listener serves once it accepts. *)
let test_local_listen_full_backlog () =
  Eio_main.run @@ fun env ->
  let net = Eio.Stdenv.net env in
  Eio.Switch.run @@ fun sw ->
  let p = Filename.concat (Filename.temp_dir "full" "") "s" in
  let l =
    Eio_net_unix.Local.listen ~sw ~net ~backlog:1 ~perm:0o600 (Fpath.v p)
  in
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
  let id = file_id p in
  (match Eio.Switch.run (fun sw -> listen ~replace:true ~sw ~net p) with
  | _ -> Alcotest.fail "replaced a listener whose backlog is full"
  | exception Eio.Io (Eio.Exn.X (Eio_unix.Unix_error (Unix.EADDRINUSE, _, _)), _)
    ->
      ());
  Alcotest.(check bool) "the first socket kept" true (file_id p = id);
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
           (Eio_net_unix.Local.connect ~sw ~net (Fpath.v p))))

(* The lock belongs to the listener, not to its name: once somebody removes
   the name, a second Local.listen still cannot claim it while the first
   listener's switch is alive. *)
let test_local_listen_lock_outlives_name () =
  Eio_main.run @@ fun env ->
  let net = Eio.Stdenv.net env in
  let p = Filename.concat (Filename.temp_dir "locked" "") "s" in
  Eio.Switch.run @@ fun sw ->
  ignore (listen ~sw ~net p);
  Unix.unlink p;
  match Eio.Switch.run (fun sw -> listen ~sw ~net p) with
  | _ -> Alcotest.fail "bound a second listener beside the first one's lock"
  | exception Eio.Io (Eio.Exn.X (Eio_unix.Unix_error (Unix.EADDRINUSE, _, _)), _)
    ->
      ()

(* Local.claim names the file whose lock is a listener's claim: the claim
   is [path.lock], and a second listener takes the name once the first one's
   claim is moved out of its way. *)
let test_local_claim () =
  Eio_main.run @@ fun env ->
  let net = Eio.Stdenv.net env in
  let dir = Filename.temp_dir "claim" "" in
  let p = Filename.concat dir "s" in
  Alcotest.(check string)
    "the claim" (p ^ ".lock")
    (Fpath.to_string (Eio_net_unix.Local.claim (Fpath.v p)));
  Eio.Switch.run @@ fun sw ->
  ignore (listen ~sw ~net p);
  Unix.unlink p;
  Unix.rename
    (Fpath.to_string (Eio_net_unix.Local.claim (Fpath.v p)))
    (Filename.concat dir "held");
  ignore (listen ~sw ~net p)

(* A symbolic link is not a stale socket, even to a caller that asks to
   replace one. Refusing it leaves both the link and its target
   byte-identical; an unconditional unlink would at least remove the link. *)
let test_local_listen_symlink () =
  Eio_main.run @@ fun env ->
  let net = Eio.Stdenv.net env in
  let dir = Filename.temp_dir "symlink" "" in
  let target = Filename.concat dir "sentinel" in
  let p = Filename.concat dir "socket" in
  Out_channel.with_open_bin target (fun oc -> output_string oc "keep me");
  Unix.symlink target p;
  (match Eio.Switch.run (fun sw -> listen ~replace:true ~sw ~net p) with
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

(* A symbolic link where the lock goes is refused, not followed: a lock
   opened through it would create its target, a file in another directory.
   The listen fails as for a name in use and binds nothing. *)
let test_local_listen_lock_symlink () =
  Eio_main.run @@ fun env ->
  let net = Eio.Stdenv.net env in
  let dir = Filename.temp_dir "locklink" "" in
  let target = Filename.concat (Filename.temp_dir "elsewhere" "") "planted" in
  let p = Filename.concat dir "s" in
  Unix.symlink target (p ^ ".lock");
  (match Eio.Switch.run (fun sw -> listen ~sw ~net p) with
  | _ -> Alcotest.fail "took a lock through a symbolic link"
  | exception Eio.Io (Eio.Exn.X (Eio_unix.Unix_error (Unix.EADDRINUSE, _, _)), _)
    ->
      ());
  Alcotest.(check bool) "the target not made" false (Sys.file_exists target);
  Alcotest.(check bool) "nothing bound" false (Sys.file_exists p)

(* A path no socket address holds is bound through its directory, and
   served; releasing the switch removes it. Releasing the switch after
   another file took the socket's path leaves that file. *)
let test_local_listen_long () =
  Eio_main.run @@ fun env ->
  let net = Eio.Stdenv.net env in
  let long = Filename.concat (deep 200) "socket" in
  Eio.Switch.run (fun sw ->
      let listening = listen ~sw ~net long in
      Eio.Fiber.both
        (fun () ->
          let flow, _ = Eio.Net.accept ~sw listening in
          Eio.Flow.copy_string "long" flow;
          Eio.Flow.close flow)
        (fun () ->
          Alcotest.(check string)
            "served" "long"
            (Eio.Buf_read.parse_exn ~max_size:64 Eio.Buf_read.take_all
               (Eio_net_unix.Local.connect ~sw ~net (Fpath.v long)))));
  Alcotest.(check bool) "removed on release" false (Sys.file_exists long);
  let p = Filename.concat (Filename.temp_dir "moved" "") "s" in
  Eio.Switch.run (fun sw ->
      ignore (listen ~sw ~net p);
      Unix.unlink p;
      Out_channel.with_open_bin p (fun oc -> output_string oc "another"));
  Alcotest.(check string)
    "another file kept" "another"
    (In_channel.with_open_bin p In_channel.input_all)

(* The system the cases run on, as uname -s names it. *)
let system =
  lazy
    (let ic = Unix.open_process_args_in "uname" [| "uname"; "-s" |] in
     let s = String.trim (In_channel.input_all ic) in
     ignore (Unix.close_process_in ic);
     s)

(* Local reaches a socket from its directory on Linux, macOS and FreeBSD; other
   systems refuse with ENOSYS. *)
let local f () =
  match Lazy.force system with
  | "Linux" | "Darwin" | "FreeBSD" -> f ()
  | _ -> Alcotest.skip ()

(* Lets the event loop run, and take the results of the system threads, 64
   times or until [until ()]. *)
let settle ?(until = fun () -> false) () =
  for _ = 1 to 64 do
    if not (until ()) then Eio_unix.run_in_systhread ignore
  done

(* Runs [f] with [Eio_unix.sleep] on [mono]. *)
let with_mono_clock mono f =
  Effect.Deep.match_with f ()
    {
      retc = Fun.id;
      exnc = raise;
      effc =
        (fun (type a) (e : a Effect.t) ->
          match e with
          | Eio_unix.Private.Get_monotonic_clock ->
              Some
                (fun (k : (a, _) Effect.Deep.continuation) ->
                  Effect.Deep.continue k
                    (mono :> Eio.Time.Mono.ty Eio.Resource.t))
          | _ -> None);
    }

(* A listener whose backlog is full: on Linux a connect waits for room, and
   a timeout ends the wait, and an accept that makes room lets it through;
   on macOS and FreeBSD a connect is refused at once. *)
let test_local_connect_full_backlog () =
  Eio_main.run @@ fun env ->
  let net = Eio.Stdenv.net env in
  Eio.Switch.run @@ fun sw ->
  let p = Filename.concat (Filename.temp_dir "full" "") "s" in
  let l =
    Eio_net_unix.Local.listen ~sw ~net ~backlog:1 ~perm:0o600 (Fpath.v p)
  in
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
  Alcotest.(check bool) "the backlog takes some" true (fill 0 > 0);
  let connect () = Eio_net_unix.Local.connect ~sw ~net (Fpath.v p) in
  match Lazy.force system with
  | "Darwin" | "FreeBSD" -> (
      match connect () with
      | _ -> Alcotest.fail "connected past a full backlog"
      | exception
          Eio.Io (Eio.Net.E (Eio.Net.Connection_failure (Eio.Net.Refused _)), _)
        ->
          ())
  | _ ->
      let clock = Eio_mock.Clock.make () in
      let mono = Eio_mock.Clock.Mono.make () in
      let result = ref None and stuck = ref false in
      Eio.Fiber.both
        (fun () ->
          result :=
            Some
              (Eio.Time.with_timeout clock 1.0 (fun () ->
                   Ok (ignore (with_mono_clock mono connect)))))
        (fun () ->
          (* The connect first opens the directory in a system thread, which
             no cancellation ends, then sleeps between attempts on [mono]:
             the timeout fires once it waits for room. *)
          let waiting () =
            Option.is_some !result || Eio_mock.Clock.Mono.try_advance mono
          in
          while not (waiting ()) do
            Eio_unix.run_in_systhread ignore
          done;
          Eio_mock.Clock.advance clock;
          settle ~until:(fun () -> Option.is_some !result) ();
          (* A connect that ignores its cancellation is let through. *)
          if Option.is_none !result then begin
            stuck := true;
            ignore (Eio.Net.accept ~sw l);
            while Option.is_none !result do
              ignore (Eio_mock.Clock.Mono.try_advance mono);
              Eio_unix.run_in_systhread ignore
            done
          end);
      Alcotest.(check bool) "the timeout ends the wait" false !stuck;
      Alcotest.(check bool) "timed out" true (!result = Some (Error `Timeout));
      Eio.Fiber.both
        (fun () -> ignore (connect ()))
        (fun () ->
          settle ();
          ignore (Eio.Net.accept ~sw l))

(* The kernel error a connect's Eio error retains: EAGAIN unclassified, and
   ECONNREFUSED inside its [Refused]. *)
let connect_errno = function
  | Eio.Io
      ( ( Eio.Exn.X (Eio_unix.Unix_error (e, _, _))
        | Eio.Net.E
            (Connection_failure (Refused (Eio_unix.Unix_error (e, _, _)))) ),
        _ ) ->
      Some e
  | _ -> None

(* A connect that does not wait: on a full backlog it raises at once the
   error the kernel answered a native connect with (EAGAIN on Linux,
   ECONNREFUSED on macOS), and never sleeps for room. *)
let test_local_connect_without_waiting () =
  Eio_main.run @@ fun env ->
  let net = Eio.Stdenv.net env in
  Eio.Switch.run @@ fun sw ->
  let p = Filename.concat (Filename.temp_dir "full" "") "s" in
  let _l =
    Eio_net_unix.Local.listen ~sw ~net ~backlog:1 ~perm:0o600 (Fpath.v p)
  in
  let rec fill n =
    let s = Unix.socket ~cloexec:true Unix.PF_UNIX Unix.SOCK_STREAM 0 in
    Unix.set_nonblock s;
    match Unix.connect s (Unix.ADDR_UNIX p) with
    | () ->
        Eio.Switch.on_release sw (fun () -> Unix.close s);
        fill (n + 1)
    | exception Unix.Unix_error (((EAGAIN | ECONNREFUSED) as e), _, _) ->
        Unix.close s;
        (n, e)
  in
  let taken, refusal = fill 0 in
  Alcotest.(check bool) "the backlog takes some" true (taken > 0);
  let mono = Eio_mock.Clock.Mono.make () in
  let answer =
    Eio.Fiber.first
      (fun () ->
        with_mono_clock mono @@ fun () ->
        match Eio_net_unix.Local.connect ~wait:false ~sw ~net (Fpath.v p) with
        | _ -> `Connected
        | exception (Eio.Io _ as e) -> `Refused (connect_errno e))
      (fun () ->
        (* The connect opens the directory in a system thread first; a sleep
           on [mono] is a wait for room. *)
        while not (Eio_mock.Clock.Mono.try_advance mono) do
          Eio_unix.run_in_systhread ignore
        done;
        `Waited)
  in
  match answer with
  | `Refused (Some e) ->
      Alcotest.(check string)
        "the kernel's refusal"
        (Unix.error_message refusal)
        (Unix.error_message e)
  | `Refused None -> Alcotest.fail "a refusal without its kernel error"
  | `Connected -> Alcotest.fail "connected past a full backlog"
  | `Waited -> Alcotest.fail "waited for room"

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
  Eio_main.run @@ fun env ->
  let net = Eio.Stdenv.net env in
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
          (Eio_net_unix.Local.listen ~sw ~net ~backlog:4096 ~perm:0o600
             (Fpath.v p));
        Atomic.set phase ((4 * i) + 1);
        Eio.Promise.await watched;
        Atomic.set phase ((4 * i) + 2)
      done);
  Alcotest.(check int)
    "the watcher reached every listener" cycles (Atomic.get reached);
  Alcotest.(check int) "no connection refused" 0 (Atomic.get refused)

let suite =
  ( "eio_net_unix",
    [
      Alcotest.test_case "a local listener's mode, from its creation" `Quick
        (local test_local_listen_perm);
      Alcotest.test_case "a local listener reports its path" `Quick
        (local test_local_listening_addr);
      Alcotest.test_case "a message and its descriptors" `Quick
        (local test_local_receive);
      Alcotest.test_case "descriptors through a long socket path" `Quick
        (local test_local_receive_long);
      Alcotest.test_case "a local listener over an existing file" `Quick
        (local test_local_listen_existing);
      Alcotest.test_case "a live local listener is not displaced" `Quick
        (local test_local_listen_active);
      Alcotest.test_case "a full local listener is not displaced" `Quick
        (local test_local_listen_full_backlog);
      Alcotest.test_case "a local listener's claim outlives its name" `Quick
        (local test_local_listen_lock_outlives_name);
      Alcotest.test_case "the file of a local listener's claim" `Quick
        (local test_local_claim);
      Alcotest.test_case "a local datagram socket at its path" `Quick
        (local test_local_bind_datagram);
      Alcotest.test_case "a local datagram socket's claim" `Quick
        (local test_local_bind_datagram_claim);
      Alcotest.test_case "a local listener refuses a symbolic link" `Quick
        (local test_local_listen_symlink);
      Alcotest.test_case "a local listener's lock is no symbolic link" `Quick
        (local test_local_listen_lock_symlink);
      Alcotest.test_case "a local listener at a long path, and released" `Quick
        (local test_local_listen_long);
      Alcotest.test_case "a local listener's name stands once listening" `Quick
        (local test_local_listen_stands_listening);
      Alcotest.test_case "the longest path an address holds" `Quick
        (local test_local_max_path_length);
      Alcotest.test_case "a local socket by a path of any length" `Quick
        (local test_local_connect);
      Alcotest.test_case "a local socket that is missing or refusing" `Quick
        (local test_local_errors);
      Alcotest.test_case "a local connect refuses a symbolic link" `Quick
        (local test_local_connect_symlink);
      Alcotest.test_case "a local connect to a directory searched, not read"
        `Quick
        (local test_local_connect_search_only);
      Alcotest.test_case "a local connect to a full backlog" `Quick
        (local test_local_connect_full_backlog);
      Alcotest.test_case "a local connect that does not wait" `Quick
        (local test_local_connect_without_waiting);
      Alcotest.test_case "connected datagram batch" `Quick
        test_connected_datagram_batch;
      Alcotest.test_case "connected datagram duplex" `Quick
        test_connected_datagram_duplex;
      Alcotest.test_case "connected datagram concurrent senders" `Quick
        test_connected_datagram_concurrent_senders;
      Alcotest.test_case "connected datagram send refused" `Quick
        test_connected_datagram_send_refused;
      Alcotest.test_case "connected datagram too large to send" `Quick
        test_connected_datagram_send_too_large;
      Alcotest.test_case "connected datagram send after the switch" `Quick
        test_connected_datagram_send_after_switch;
      Alcotest.test_case "offloaded write refused" `Quick
        test_offload_write_refused;
      Alcotest.test_case "offloaded write skips empty buffers" `Quick
        test_offload_write_skips_empty_buffers;
      Alcotest.test_case "offloaded write reads a bounded prefix" `Quick
        test_offload_write_reads_a_bounded_prefix;
      Alcotest.test_case "connected datagram error after a datagram" `Quick
        test_connected_datagram_error_after_a_datagram;
      Alcotest.test_case "connected datagram longer than max_length" `Quick
        test_connected_datagram_oversized;
      Alcotest.test_case "connected datagram too long to send" `Quick
        test_connected_datagram_oversized_send;
      Alcotest.test_case "connected datagram backpressure" `Quick
        test_connected_datagram_backpressure;
      Alcotest.test_case "a parked send survives a receive" `Quick
        test_connected_datagram_send_survives_receive;
      Alcotest.test_case "reject excessive datagram batch" `Quick
        test_connected_datagram_rejects_excessive_batch;
    ] )
