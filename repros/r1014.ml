(* ocaml-multicore/eio#1014: a receive on an (unconnected) UDP socket ignores
   the ICMP port unreachable an earlier send brought, as Linux and macOS do.
   Each case prints "ok" or what it saw instead; the program exits 1 if any
   case fails. *)

let lo4 = Eio.Net.Ipaddr.V4.loopback
let lo6 = Eio.Net.Ipaddr.V6.loopback

let port s =
  match Eio_unix.Resource.fd_opt s with
  | None -> assert false
  | Some fd -> (
      Eio_unix.Fd.use_exn "getsockname" fd @@ fun u ->
      match Unix.getsockname u with
      | Unix.ADDR_INET (_, p) -> p
      | _ -> assert false)

let socket ~sw net ip = Eio.Net.datagram_socket ~sw net (`Udp (ip, 0))
let addr ip s = `Udp (ip, port s)

(* A port no socket holds: one a socket held until it closed. *)
let closed net ip = Eio.Switch.run @@ fun sw -> addr ip (socket ~sw net ip)
let x = [ Cstruct.of_string "x" ]
let y = [ Cstruct.of_string "y" ]
let failed = ref false

let case name f =
  match f () with
  | Ok () -> Printf.printf "%s: ok\n%!" name
  | Error e ->
      failed := true;
      Printf.printf "%s: FAIL %s\n%!" name e
  | exception e ->
      failed := true;
      Printf.printf "%s: FAIL %s\n%!" name (Printexc.to_string e)

let recv_within clock s t =
  let buf = Cstruct.create 8 in
  match Eio.Time.with_timeout_exn clock t (fun () -> Eio.Net.recv s buf) with
  | src, n -> `Got (src, Cstruct.to_string (Cstruct.sub buf 0 n))
  | exception Eio.Time.Timeout -> `Timeout

let pp_addr = function `Udp (_, p) -> Printf.sprintf "udp:%d" p | `Unix p -> p

let expect_timeout = function
  | `Timeout -> Ok ()
  | `Got (src, d) ->
      Error (Printf.sprintf "received %S from %s" d (pp_addr src))

let expect_from want = function
  | `Got (src, "y") when src = want -> Ok ()
  | `Got (src, d) ->
      Error (Printf.sprintf "received %S from %s" d (pp_addr src))
  | `Timeout -> Error "no datagram within 2 s"

let ( let* ) = Result.bind

let () =
  Eio_main.run @@ fun env ->
  let net = Eio.Stdenv.net env and clock = Eio.Stdenv.clock env in
  let settle () = Eio.Time.sleep clock 0.2 in
  let family tag ip =
    (* #988: the receive after a send to a closed port waits. *)
    case (tag ^ " send to a closed port, then recv waits") (fun () ->
        Eio.Switch.run @@ fun sw ->
        let s = socket ~sw net ip in
        Eio.Net.send s ~dst:(closed net ip) x;
        settle ();
        expect_timeout (recv_within clock s 1.));
    (* Many resets pending: the receive still finds the datagram behind them. *)
    case (tag ^ " 50 resets pending, then a datagram") (fun () ->
        Eio.Switch.run @@ fun sw ->
        let s = socket ~sw net ip and p = socket ~sw net ip in
        for _ = 1 to 50 do
          Eio.Net.send s ~dst:(closed net ip) x
        done;
        settle ();
        Eio.Net.send p ~dst:(addr ip s) y;
        expect_from (addr ip p) (recv_within clock s 2.));
    (* A datagram queued before the reset arrives is received first, and the
       next receive waits. *)
    case (tag ^ " datagram, then reset, then recv recv") (fun () ->
        Eio.Switch.run @@ fun sw ->
        let s = socket ~sw net ip and p = socket ~sw net ip in
        Eio.Net.send p ~dst:(addr ip s) y;
        settle ();
        Eio.Net.send s ~dst:(closed net ip) x;
        settle ();
        let* () = expect_from (addr ip p) (recv_within clock s 2.) in
        expect_timeout (recv_within clock s 1.));
    (* A receive already waiting when the reset arrives keeps waiting, and
       takes the datagram sent after. *)
    case (tag ^ " recv waiting while the reset arrives") (fun () ->
        Eio.Switch.run @@ fun sw ->
        let s = socket ~sw net ip and p = socket ~sw net ip in
        let got =
          Eio.Fiber.fork_promise ~sw (fun () -> recv_within clock s 3.)
        in
        settle ();
        Eio.Net.send s ~dst:(closed net ip) x;
        settle ();
        Eio.Net.send p ~dst:(addr ip s) y;
        expect_from (addr ip p) (Eio.Promise.await_exn got));
    (* The retried receive is still cancelled, and the socket still works. *)
    case (tag ^ " recv cancelled after a reset, socket still usable") (fun () ->
        Eio.Switch.run @@ fun sw ->
        let s = socket ~sw net ip and p = socket ~sw net ip in
        Eio.Net.send s ~dst:(closed net ip) x;
        settle ();
        let* () = expect_timeout (recv_within clock s 0.5) in
        Eio.Net.send p ~dst:(addr ip s) y;
        expect_from (addr ip p) (recv_within clock s 2.))
  in
  family "v4" lo4;
  family "v6" lo6;
  if !failed then exit 1
