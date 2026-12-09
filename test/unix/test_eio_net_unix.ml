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

let suite =
  ( "eio_net_unix",
    [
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
