external sun_path_size : unit -> int = "caml_eio_net_sun_path_size"

let max_length = sun_path_size () - 1

external connect_at : Unix.file_descr -> Unix.file_descr -> string -> unit
  = "caml_eio_net_connect_at"

external bind_at : Unix.file_descr -> Unix.file_descr -> string -> unit
  = "caml_eio_net_bind_at"

external lock_file : string -> Unix.file_descr = "caml_eio_net_local_lock"

let fits path = String.length (Fpath.to_string path) <= max_length

(* [at_dir f path] is [f dir name], [dir] the directory of [path] opened for
   the call and [name] its base name, which the address of a socket relative
   to [dir] holds (local_connect.c). *)
let at_dir f path =
  let dir, name = Fpath.split_base path in
  let dir =
    Unix.openfile (Fpath.to_string dir) [ Unix.O_RDONLY; Unix.O_CLOEXEC ] 0
  in
  Fun.protect
    ~finally:(fun () -> Unix.close dir)
    (fun () -> f dir (Fpath.to_string name))

(* unix-socket.c, unix_sockaddr_init: a path an address holds is used as it
   is, a longer one from its directory. *)
let connect_unix sock path =
  if fits path then Unix.connect sock (Unix.ADDR_UNIX (Fpath.to_string path))
  else at_dir (fun dir name -> connect_at dir sock name) path

let bind_unix sock path =
  if fits path then Unix.bind sock (Unix.ADDR_UNIX (Fpath.to_string path))
  else at_dir (fun dir name -> bind_at dir sock name) path

(* A waiting connect blocks on a full backlog in a pool thread. An immediate
   connect sets nonblocking mode before entering the kernel. The address is
   [connect_unix]'s: a directory is opened only for a path no address holds. *)
let connect_native ?(nonblock = false) path =
  let sock = Unix.socket ~cloexec:true Unix.PF_UNIX Unix.SOCK_STREAM 0 in
  match
    if nonblock then Unix.set_nonblock sock;
    Eio_unix.run_in_systhread ~label:"local-connect" (fun () ->
        connect_unix sock path)
  with
  | () ->
      Unix.set_nonblock sock;
      sock
  | exception ex -> (
      Unix.close sock;
      match ex with
      | Unix.Unix_error (e, fn, arg) -> raise (Eio_unix.Err.v e fn arg)
      | ex -> raise ex)

type _ platform =
  | Generic : [ `Generic ] platform
  | Unix : [ `Generic | `Unix ] platform

let connect : type tag.
    tag platform ->
    sw:Eio.Switch.t ->
    net:tag Eio.Net.ty Eio.Resource.t ->
    Fpath.t ->
    tag Eio.Net.stream_socket_ty Eio.Resource.t =
 fun platform ~sw ~net path ->
  let s = Fpath.to_string path in
  let native () =
    Eio_unix.Net.import_socket_stream ~sw ~close_unix:true (connect_native path)
  in
  match (platform, fits path) with
  | Generic, true ->
      (Eio.Net.connect ~sw
         (net :> [ `Generic ] Eio.Net.ty Eio.Resource.t)
         (`Unix s)
        : [ `Generic ] Eio.Net.stream_socket_ty Eio.Resource.t)
  | Unix, true ->
      (Eio.Net.connect ~sw
         (net :> [ `Generic | `Unix ] Eio.Net.ty Eio.Resource.t)
         (`Unix s)
        : Eio_unix.Net.stream_socket_ty Eio.Resource.t)
  | Generic, false ->
      (native () :> [ `Generic ] Eio.Net.stream_socket_ty Eio.Resource.t)
  | Unix, false -> (native () :> Eio_unix.Net.stream_socket_ty Eio.Resource.t)

let connect_now ~sw path =
  Eio_unix.Net.import_socket_stream ~sw ~close_unix:true
    (connect_native ~nonblock:true path)

let receive ~sw ~max_fds ~max flow =
  let b = Buffer.create 4096 and buf = Cstruct.create 65536 in
  let rec go fds =
    let room = max_fds - List.length fds in
    match Eio_unix.Net.recv_msg_with_fds flow ~sw ~max_fds:room [ buf ] with
    | exception End_of_file -> Ok (Buffer.contents b, fds)
    | 0, got -> Ok (Buffer.contents b, fds @ got)
    | n, got when Buffer.length b + n > max ->
        List.iter Eio_unix.Fd.close (fds @ got);
        Error `Too_long
    | n, got ->
        Buffer.add_string b (Cstruct.to_string ~len:n buf);
        go (fds @ got)
  in
  go []

let eio f =
  try f ()
  with Unix.Unix_error (e, fn, arg) -> raise (Eio_unix.Err.v e fn arg)

(* Importing a pipe can change the flags of its open file description, which
   every process holding it shares: restore them before another inherits it. *)
let with_flow what fd f =
  let blocking = Eio_unix.Fd.is_blocking fd in
  Eio_unix.Fd.use_exn what fd @@ fun raw ->
  let restore () =
    eio (fun () ->
        if blocking then Unix.clear_nonblock raw else Unix.set_nonblock raw)
  in
  Fun.protect ~finally:restore @@ fun () ->
  Eio.Switch.run @@ fun sw ->
  f (Eio_unix.File.import_rw ~sw ~close_unix:false raw)

let write fd s = with_flow "Local.write" fd (Eio.Flow.copy_string s)

let read fd buf =
  with_flow "Local.read" fd @@ fun flow ->
  try Eio.Flow.single_read flow buf with End_of_file -> 0

let file_id p =
  let s = Unix.LargeFile.lstat p in
  (s.st_dev, s.st_ino)

(* bind(2) makes the socket's file with the modes the process's umask
   leaves, so the mask is [lnot perm] for the call, as OpenSSH's ssh-agent
   sets it. The lock keeps each bind under its own mask. *)
let umask = Eio.Mutex.create ()

let bind fd ~perm path =
  Eio.Mutex.use_ro umask (fun () ->
      let mask = Unix.umask (0o777 land lnot perm) in
      Fun.protect
        ~finally:(fun () -> ignore (Unix.umask mask))
        (fun () -> bind_unix fd path))

(* A nonblocking connect distinguishes a stale socket from one whose peer is
   alive: a stream listener that answers a connection, a datagram socket a peer
   would still reach. A full backlog, a permission refusal and every other
   answer keep the name: only a refusal by a socket with nobody behind it, or a
   name that went away, makes the socket we just examined stale. *)
let live_socket kind path =
  let fd = Unix.socket ~cloexec:true Unix.PF_UNIX kind 0 in
  Fun.protect ~finally:(fun () -> Unix.close fd) @@ fun () ->
  Unix.set_nonblock fd;
  match connect_unix fd path with
  | () -> true
  | exception Unix.Unix_error ((ENOENT | ECONNREFUSED), _, _) -> false
  | exception Unix.Unix_error _ -> true

let claim path = Fpath.add_ext "lock" path

let unlink_if_id p id =
  match file_id p with
  | id' -> if id' = id then Unix.unlink p
  | exception Unix.Unix_error (ENOENT, _, _) -> ()

let clear_stale_socket kind path =
  let p = Fpath.to_string path in
  match Unix.lstat p with
  | { st_kind = S_SOCK; _ } as s ->
      if live_socket kind path then
        raise (Unix.Unix_error (EADDRINUSE, "bind", p));
      unlink_if_id p (s.st_dev, s.st_ino)
  | _ -> raise (Unix.Unix_error (EADDRINUSE, "bind", p))
  | exception Unix.Unix_error (ENOENT, _, _) -> ()

(* The name a socket is bound to before it takes [path]: a sibling no other
   claim of [path] can use while this one holds the lock. *)
let binding path = Fpath.add_ext "bind" path

(* A socket a claim of the same name left at [binding path] when its process
   died between the bind and the rename. *)
let clear_binding p =
  match Unix.lstat p with
  | { st_kind = S_SOCK; st_dev; st_ino; _ } -> unlink_if_id p (st_dev, st_ino)
  | _ -> raise (Unix.Unix_error (EADDRINUSE, "bind", p))
  | exception Unix.Unix_error (ENOENT, _, _) -> ()

(* The claim a bound name is. The exclusive lock on [claim path] is
   taken before the name is examined and held until the release cleanup has
   unlinked the entry, so two claims of one name exclude each other however
   long the first lives, and [sw] owns the claim. With [ready] -- a stream
   socket's listen -- the socket is bound at [binding path] and [ready]
   finishes it there before rename(2) gives it [path], so [path] never names a
   socket that refuses a connection for want of its listen. Without it the
   socket is bound at [path] itself: a datagram socket needs nothing more, and
   the address bind(2) records, which getsockname(2) and a peer's recvfrom(2)
   report, stays the bound path through a rename. [k] takes the
   descriptor before the release cleanup is registered, so that cleanup
   removes [path] before [k]'s own release closes the socket. A failure of
   [ready], of the rename or of [k] closes the socket, removes the entry the
   bind made, and gives up the claim. A base name no address holds, from any
   directory, is refused before the lock file is made. *)
let bind_claimed ~sw ~perm ~kind ?ready path k =
  let p = Fpath.to_string path in
  let at = if Option.is_some ready then binding path else path in
  let b = Fpath.to_string at in
  if String.length (Fpath.basename at) > max_length then
    raise (Unix.Unix_error (ENAMETOOLONG, "bind", p));
  let lock = lock_file (Fpath.to_string (claim path)) in
  let keep_lock = ref false in
  Fun.protect
    ~finally:(fun () -> if not !keep_lock then Unix.close lock)
    (fun () ->
      clear_stale_socket kind path;
      if Option.is_some ready then clear_binding b;
      let fd = Unix.socket ~cloexec:true Unix.PF_UNIX kind 0 in
      match bind fd ~perm at with
      | exception e ->
          Unix.close fd;
          raise e
      | () -> (
          match file_id b with
          | id -> (
              match
                Option.iter
                  (fun ready ->
                    ready fd;
                    Unix.rename b p)
                  ready
              with
              | exception e ->
                  Unix.close fd;
                  unlink_if_id b id;
                  raise e
              | () -> (
                  match k fd with
                  | r ->
                      Eio.Switch.on_release sw (fun () ->
                          eio @@ fun () ->
                          Fun.protect
                            ~finally:(fun () -> Unix.close lock)
                            (fun () -> unlink_if_id p id));
                      keep_lock := true;
                      r
                  | exception e ->
                      Unix.close fd;
                      unlink_if_id p id;
                      raise e))
          | exception e ->
              Unix.close fd;
              raise e))

(* The largest backlog a C int holds, which listen(2) caps at somaxconn. *)
let max_backlog = Int32.(to_int max_int)

let listen ~sw ~backlog ~perm path =
  eio @@ fun () ->
  bind_claimed ~sw ~perm ~kind:Unix.SOCK_STREAM path ~ready:(fun fd ->
      Unix.listen fd backlog)
  @@ fun fd ->
  Unix.set_nonblock fd;
  Eio_unix.Net.import_socket_listening ~sw ~close_unix:true fd

(* A datagram socket bound at [path]: the entry is what a peer connects or
   sends to, and the claim on the name is [listen]'s. *)
let bind_datagram ~sw ~perm path =
  eio @@ fun () -> bind_claimed ~sw ~perm ~kind:Unix.SOCK_DGRAM path Fun.id
