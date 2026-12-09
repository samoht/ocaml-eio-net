external sun_path_size : unit -> int = "caml_eio_net_sun_path_size"

let max_path_length = sun_path_size () - 1

type fd = Unix.file_descr

external connect_at_dir : fd -> fd -> string -> unit = "caml_eio_net_connect_at"
external bind_at : fd -> fd -> string -> unit = "caml_eio_net_bind_at"
external private_dir : fd -> string -> fd = "caml_eio_net_private_dir"
external chmod_at : fd -> string -> int -> unit = "caml_eio_net_chmod_at"
external id_at : fd -> string -> bool * int64 * int64 = "caml_eio_net_id_at"
external link_at : fd -> string -> fd -> string -> unit = "caml_eio_net_link_at"
external unlink_at : fd -> string -> bool -> unit = "caml_eio_net_unlink_at"
external lock_at : fd -> string -> fd = "caml_eio_net_lock_at"

let eio f =
  try f ()
  with Unix.Unix_error (e, fn, arg) -> raise (Eio_unix.Err.v e fn arg)

let receive ~sw ~max_fds ~max_length flow =
  let b = Buffer.create 4096 and buf = Cstruct.create 65536 in
  let rec go fds =
    let room = max_fds - List.length fds in
    match Eio_unix.Net.recv_msg_with_fds flow ~sw ~max_fds:room [ buf ] with
    | exception End_of_file -> Ok (Buffer.contents b, fds)
    | 0, got -> Ok (Buffer.contents b, fds @ got)
    | n, got when Buffer.length b + n > max_length ->
        List.iter Eio_unix.Fd.close (fds @ got);
        Error `Too_long
    | n, got ->
        Buffer.add_string b (Cstruct.to_string ~len:n buf);
        go (fds @ got)
  in
  go []

(* [path]'s base name. [fn] names the caller in a message. *)
let base ~fn path =
  match Fpath.basename path with
  | "" -> Fmt.invalid_arg "%s: path is %a, which names no file" fn Fpath.pp path
  | name -> name

(* The directory that holds [path], opened for reading on [sw], which gives the
   descriptor the system calls below resolve [path]'s base name from. *)
let parent ~fn ~sw path =
  let name = base ~fn path in
  let dir =
    eio (fun () ->
        Unix.openfile
          (Fpath.to_string (Fpath.parent path))
          [ Unix.O_RDONLY; Unix.O_CLOEXEC ]
          0)
  in
  (Eio_unix.Fd.of_unix ~sw ~close_unix:true dir, name)

(* A path an address holds is connected by that address, as connect_at_dir
   connects a base name, refusing a symbolic link: its directory is then
   searched, never read. *)
let connect_by_address sock path =
  let p = Fpath.to_string path in
  if (Unix.lstat p).st_kind = S_LNK then
    raise (Unix.Unix_error (ELOOP, "connect", p));
  Unix.connect sock (Unix.ADDR_UNIX p)

(* unix-socket.c, unix_sockaddr_init reaches a long path from its directory
   (local_stubs.c). The socket is non-blocking, so each attempt returns at
   once: Linux refuses a connect to a full backlog with EAGAIN, and it is
   tried again after a pause, doubled up to [max_pause], which a
   cancellation ends, unless the caller does not [wait]. *)
let max_pause = 0.1

let connect ?(wait = true) ~sw ~net:_ path =
  let fn = "Eio_net_unix.Local.connect" in
  let name = base ~fn path in
  let sock = eio (fun () -> Unix.socket ~cloexec:true PF_UNIX SOCK_STREAM 0) in
  match
    Unix.set_nonblock sock;
    Eio.Switch.run ~name:fn @@ fun dsw ->
    let connect_once =
      if String.length (Fpath.to_string path) <= max_path_length then fun () ->
        connect_by_address sock path
      else
        let dir, name = parent ~fn ~sw:dsw path in
        fun () ->
          Eio_unix.Fd.use_exn fn dir (fun dir -> connect_at_dir dir sock name)
    in
    let rec attempt pause =
      match connect_once () with
      | () -> ()
      | exception Unix.Unix_error (EINPROGRESS, _, _) -> (
          Eio_unix.await_writable sock;
          match Unix.getsockopt_error sock with
          | None -> ()
          | Some e -> raise (Unix.Unix_error (e, "connect", name)))
      | exception Unix.Unix_error ((EAGAIN | EWOULDBLOCK), _, _) when wait ->
          Eio_unix.sleep pause;
          attempt (Float.min max_pause (2. *. pause))
    in
    eio (fun () -> attempt 0.001)
  with
  | () -> Eio_unix.Net.import_socket_stream ~sw ~close_unix:true sock
  | exception e ->
      Unix.close sock;
      raise e

let ignore_unix_error f = try f () with Unix.Unix_error _ -> ()

(* A private directory in [dir], whose name nobody else holds. *)
let rec private_dir_in dir ~attempts =
  let name =
    Fmt.str ".eio-net-%d-%08x" (Unix.getpid ())
      (Random.State.bits (Random.State.make_self_init ()))
  in
  match private_dir dir name with
  | fd -> (name, fd)
  | exception Unix.Unix_error (EEXIST, _, _) when attempts > 1 ->
      private_dir_in dir ~attempts:(attempts - 1)

(* Whether nobody listens on, or is bound to, the socket [name] of [dir], of
   [kind]: an immediate connect is refused, or finds the name gone. A
   connection, one in progress, a full backlog on Linux (EAGAIN) and every
   other answer leave its socket alive, or its state unknown. *)
let stale kind dir name =
  let sock = Unix.socket ~cloexec:true PF_UNIX kind 0 in
  Fun.protect ~finally:(fun () -> Unix.close sock) @@ fun () ->
  Unix.set_nonblock sock;
  match connect_at_dir dir sock name with
  | () -> false
  | exception Unix.Unix_error ((ECONNREFUSED | ENOENT), _, _) -> true
  | exception Unix.Unix_error _ -> false

(* Remove the entry [name] of [dir] while it is still the file [id]. *)
let unlink_if dir name id =
  match id_at dir name with
  | _, dev, ino when (dev, ino) = id -> unlink_at dir name false
  | _ -> ()
  | exception Unix.Unix_error (ENOENT, _, _) -> ()

(* bind(2) makes the socket's file with the modes the process's umask leaves,
   and changing the umask would change them for every thread. The socket is
   bound in a directory of its own, which no other user can enter, its mode
   set there, and it listens before it is linked to [name]: a peer reaches it
   only with its final mode. linkat(2) refuses a name that is taken. When
   [replace], a socket nobody listens on is removed first, while it is still
   the file found there. *)
let bind_and_place dir ~replace ~backlog ~perm name =
  let tmp, private_fd = private_dir_in dir ~attempts:16 in
  Fun.protect ~finally:(fun () ->
      ignore_unix_error (fun () -> unlink_at private_fd "s" false);
      Unix.close private_fd;
      ignore_unix_error (fun () -> unlink_at dir tmp true))
  @@ fun () ->
  let sock = Unix.socket ~cloexec:true PF_UNIX SOCK_STREAM 0 in
  match
    bind_at private_fd sock "s";
    chmod_at private_fd "s" perm;
    let _, dev, ino = id_at private_fd "s" in
    Unix.listen sock backlog;
    let in_use () = raise (Unix.Unix_error (EADDRINUSE, "bind", name)) in
    let link () =
      try link_at private_fd "s" dir name
      with Unix.Unix_error (EEXIST, _, _) -> in_use ()
    in
    (match id_at dir name with
    | exception Unix.Unix_error (ENOENT, _, _) -> link ()
    | true, dev', ino' when replace && stale SOCK_STREAM dir name ->
        unlink_if dir name (dev', ino');
        link ()
    | _ -> in_use ());
    Unix.set_nonblock sock;
    (dev, ino)
  with
  | id -> (sock, id)
  | exception e ->
      Unix.close sock;
      raise e

(* A datagram socket is bound at [path] itself, the base name [name] of [dir],
   so that the address getsockname(2) and a receiver's recvfrom(2) report is
   [path]. bind(2) makes its file with the modes the umask leaves, and [perm]
   is set on it at once. *)
let bind_in_place dir ~replace ~perm ~name path =
  let in_use () = raise (Unix.Unix_error (EADDRINUSE, "bind", name)) in
  (match id_at dir name with
  | exception Unix.Unix_error (ENOENT, _, _) -> ()
  | true, dev, ino when replace && stale SOCK_DGRAM dir name ->
      unlink_if dir name (dev, ino)
  | _ -> in_use ());
  let sock = Unix.socket ~cloexec:true PF_UNIX SOCK_DGRAM 0 in
  match
    (try Unix.bind sock (Unix.ADDR_UNIX path)
     with Unix.Unix_error (EADDRINUSE, _, _) -> in_use ());
    let _, dev, ino = id_at dir name in
    match chmod_at dir name perm with
    | () ->
        Unix.set_nonblock sock;
        (dev, ino)
    | exception e ->
        unlink_if dir name (dev, ino);
        raise e
  with
  | id -> (sock, id)
  | exception e ->
      Unix.close sock;
      raise e

(* The kernel names a listener by the path it was bound at, in its private
   directory, so its address is the path given to [listen] instead. *)
module Listening = struct
  type tag = [ `Generic | `Unix ]

  type t = {
    socket : [ `Unix_fd | tag Eio.Net.listening_socket_ty ] Eio.Resource.t;
    addr : Eio.Net.Sockaddr.stream;
  }

  let accept t ~sw = Eio.Net.accept ~sw t.socket
  let close t = Eio.Resource.close t.socket
  let listening_addr t = t.addr
  let fd t = Eio_unix.Resource.fd t.socket

  let setsockopt : type a. t -> a Eio.Net.Sockopt.t -> a -> unit =
   fun t opt v -> Eio.Net.setsockopt t.socket opt v

  let getsockopt : type a. t -> a Eio.Net.Sockopt.t -> a =
   fun t opt -> Eio.Net.getsockopt t.socket opt
end

let listening_handler = Eio_unix.Pi.listening_socket_handler (module Listening)
let claim path = Fpath.add_ext "lock" path

let listen ?(replace = false) ~sw ~net:_ ~backlog ~perm path =
  let addr = `Unix (Fpath.to_string path) in
  let dir, name = parent ~fn:"Eio_net_unix.Local.listen" ~sw path in
  (* The lock on [claim path] is the listener's claim on [name]: taken before
     the name is examined, it excludes every other claim until it is closed. *)
  let lock, sock, id =
    Eio_unix.Fd.use_exn "Eio_net_unix.Local.listen" dir @@ fun dir ->
    eio @@ fun () ->
    Eio_unix.run_in_systhread ~label:"local-listen" (fun () ->
        let lock = lock_at dir (Fpath.basename (claim path)) in
        match bind_and_place dir ~replace ~backlog ~perm name with
        | sock, id -> (lock, sock, id)
        | exception e ->
            Unix.close lock;
            raise e)
  in
  let _ : Eio_unix.Fd.t = Eio_unix.Fd.of_unix ~sw ~close_unix:true lock in
  let socket = Eio_unix.Net.import_socket_listening ~sw ~close_unix:true sock in
  (* Release runs its hooks last registered first: this one removes the name,
     then the socket and the lock are closed, and [dir], opened on [sw] before
     them all, is still open here. *)
  Eio.Switch.on_release sw (fun () ->
      Eio_unix.Fd.use_exn "Eio_net_unix.Local.listen" dir @@ fun dir ->
      ignore_unix_error (fun () -> unlink_if dir name id));
  Eio.Resource.T (Listening.{ socket; addr }, listening_handler)

let bind_datagram ?(replace = false) ~sw ~perm path =
  let fn = "Eio_net_unix.Local.bind_datagram" in
  let p = Fpath.to_string path in
  if String.length p > max_path_length then
    raise (Eio_unix.Err.v ENAMETOOLONG "bind" p);
  let dir, name = parent ~fn ~sw path in
  let lock, sock, id =
    Eio_unix.Fd.use_exn fn dir @@ fun dir ->
    eio @@ fun () ->
    Eio_unix.run_in_systhread ~label:"local-bind" (fun () ->
        let lock = lock_at dir (Fpath.basename (claim path)) in
        match bind_in_place dir ~replace ~perm ~name p with
        | sock, id -> (lock, sock, id)
        | exception e ->
            Unix.close lock;
            raise e)
  in
  let _ : Eio_unix.Fd.t = Eio_unix.Fd.of_unix ~sw ~close_unix:true lock in
  let socket = Eio_unix.Net.import_socket_datagram ~sw ~close_unix:true sock in
  Eio.Switch.on_release sw (fun () ->
      Eio_unix.Fd.use_exn fn dir @@ fun dir ->
      ignore_unix_error (fun () -> unlink_if dir name id));
  socket
