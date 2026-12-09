(** Unix-domain sockets. *)

val max_length : int
(** [max_length] is the longest path, in bytes, a Unix-domain socket address
    holds: the size of [sun_path] less its terminating NUL, 103 on macOS and 107
    on Linux. {!connect}, {!listen} and {!bind_datagram} reach a longer path
    through its directory, whose base name alone must fit; a program that binds
    or connects by the address alone is refused a longer path with
    [ENAMETOOLONG]. *)

(** The platform capability retained by a connection. A Unix connection requires
    a Unix network and supports passing descriptors. *)
type _ platform =
  | Generic : [ `Generic ] platform
  | Unix : [ `Generic | `Unix ] platform

val connect :
  'tag platform ->
  sw:Eio.Switch.t ->
  net:'tag Eio.Net.ty Eio.Resource.t ->
  Fpath.t ->
  'tag Eio.Net.stream_socket_ty Eio.Resource.t
(** [connect platform ~sw ~net path] connects to the Unix-domain stream socket
    at [path], whatever its length. A path that a socket address holds is
    connected through [net]. A longer one is reached from its directory, opened
    for the purpose, as Git's unix-socket.c reaches it by changing into that
    directory: on macOS that directory is made the working directory of the
    connecting thread alone ([pthread_fchdir_np]), on FreeBSD the connection is
    made with [connectat(2)], and on Linux through the short link
    [/proc/self/fd/<dir>/<name>]. The working directory of the process is never
    changed, and the base name must fit an address. [platform] retains the
    requested capability in the flow, including descriptor passing for
    {!constructor-Unix}. Either way a failure is the {!Eio.Io} error
    {!Eio.Net.connect} raises: a missing socket or directory is
    [Eio.Fs.Not_found], a socket nobody listens on
    [Eio.Net.Connection_failure (Refused _)]. *)

val connect_now :
  sw:Eio.Switch.t -> Fpath.t -> Eio_unix.Net.stream_socket_ty Eio.Resource.t
(** [connect_now ~sw path] attempts one nonblocking connection to the native
    Unix-domain stream socket at [path]. It returns an owned Unix flow only when
    the connection completes immediately, and otherwise raises an {!Eio.Io}
    error retaining the native errno. In particular a full backlog reports the
    platform's refusal (EAGAIN on Linux), without waiting for space, polling or
    reading a clock. Missing and stale endpoints keep their ENOENT and
    ECONNREFUSED errors.

    Like {!listen}, this is a native filesystem operation over [Fpath.t],
    independent of an {!Eio.Net.t} provider. It does not accept a confined Eio
    path. A path that a socket address holds is connected by that address and no
    directory is opened, so a caller that may search the socket's directory but
    not read it is connected. A longer one uses the same directory-relative
    addressing as {!connect}. [sw] owns the successful flow. *)

val max_backlog : int
(** [max_backlog] is the backlog that asks {!listen} for the host's most:
    listen(2) on Linux and on the BSDs, macOS among them, caps a larger backlog
    at the kernel's [somaxconn], read when it listens, rather than refusing it.
*)

val listen :
  sw:Eio.Switch.t ->
  backlog:int ->
  perm:int ->
  Fpath.t ->
  Eio_unix.Net.listening_socket_ty Eio.Resource.t
(** [listen ~sw ~backlog ~perm path] is a stream socket listening at [path],
    whose file bind(2) makes with the permission bits [perm] and no other, so
    that no peer the mode refuses ever reaches it. The socket is bound at the
    sibling [path.bind] and listens there before rename(2) gives it [path], so
    [path] never names a socket that refuses a connection for want of its
    listen: a peer that connects as soon as [path] appears reaches a listener,
    or meets a full backlog. The process's umask is [lnot perm] for the duration
    of the bind alone, and calls are serialised; a file another thread creates
    in that interval takes that mask. A socket already at [path] is replaced
    only when an immediate connection finds that nobody is listening. A listener
    that answers, whose backlog is full, or whose state cannot be established
    keeps its name and makes the bind fail; any other file there, including a
    symbolic link, is kept too. Each listener holds an exclusive [flock(2)] on
    the regular sibling file [path.lock] from before that check until after its
    release cleanup. The lock file is created if needed and retained, and a
    symbolic link is never followed. Releasing [sw] closes the socket and
    removes [path] while it is still that socket's file. A path longer than
    {!max_length} is bound, and checked for a live socket, from its directory,
    opened for the purpose, as {!connect} reaches one: on macOS that directory
    is made the working directory of the binding thread alone, on FreeBSD the
    socket is bound with [bindat(2)], and on Linux, which has neither, by a
    child forked for the bind, which changes to the directory and binds the
    socket it shares. The working directory of the process is never changed. A
    failure is an {!Eio.Io} error, made by {!Eio_unix.Err.v}: a base name whose
    [path.bind] is longer than {!max_length} is [ENAMETOOLONG], and a file or
    listener in the way, at [path] or a file other than a socket at [path.bind],
    [EADDRINUSE], unclassified. Its connections keep the Unix platform's type,
    so that they pass descriptors ({!receive}). *)

val claim : Fpath.t -> Fpath.t
(** [claim path] is the regular sibling file [path.lock] on which {!listen} and
    {!bind_datagram} hold the exclusive [flock(2)] that claims the socket name
    [path]. The lock is held for as long as the claim lives, whether or not
    [path] itself still exists, so a successor that awaits the claim's release
    awaits the end of the holder's claim. *)

val bind_datagram : sw:Eio.Switch.t -> perm:int -> Fpath.t -> Unix.file_descr
(** [bind_datagram ~sw ~perm path] is a Unix-domain datagram socket bound at
    [path], its name claimed as {!listen} claims a listening socket's: the file
    bind(2) makes carries the permission bits [perm] and no other, an existing
    socket is replaced only when a peer would find nobody behind it, and any
    other file there, including a symbolic link, keeps its name and makes the
    bind fail. It is bound at [path] itself, not renamed there as {!listen}
    binds, so its address, which getsockname(2) and a receiver's recvfrom(2)
    report, is [path]. The exclusive [flock(2)] on the regular sibling file
    [path.lock] is held from before that check until after the release cleanup,
    which removes [path] while it is still that socket's file; a claimant that
    removes the entry itself, once connected, keeps the claim. The descriptor is
    the caller's: wrap it in the blocking mode it needs and attach it to [sw],
    which owns the claim and closes it with the socket. A path longer than
    {!max_length} is bound from its directory as {!listen} binds it. A failure
    is an {!Eio.Io} error, made by {!Eio_unix.Err.v}: a base name longer than
    {!max_length} is [ENAMETOOLONG] and a file in the way [EADDRINUSE]. *)

val receive :
  sw:Eio.Switch.t ->
  max_fds:int ->
  max:int ->
  [> `Platform of [> `Unix ] | `Socket | `Stream ] Eio.Resource.t ->
  (string * Eio_unix.Fd.t list, [ `Too_long ]) result
(** [receive ~sw ~max_fds ~max flow] is the message its peer wrote on [flow] up
    to its end of sending, and the descriptors sent with it, at most [max_fds]
    of them, attached to [sw]; the system closes any more. A peer that writes
    more than [max] bytes is [Error `Too_long], read no further, and the
    descriptors it sent are closed. A failure of the socket is the {!Eio.Io}
    error its read raises. *)

val write : Eio_unix.Fd.t -> string -> unit
(** [write fd s] writes [s] whole on [fd], a descriptor {!receive} gave, a
    pipe's end among them, and leaves the flags of its open file description as
    they were: the Eio flow that writes it may make it nonblocking, which every
    process sharing the description, the one that inherits it next among them,
    would find. A failure is the {!Eio.Io} error the write raises. *)

val read : Eio_unix.Fd.t -> Cstruct.t -> int
(** [read fd buf] reads into [buf] what [fd] holds, a descriptor {!receive}
    gave, a pipe's end among them, waiting for a byte when it holds none, and is
    the number of bytes read, [0] at its end of file. It leaves the flags of the
    open file description as they were, as {!write} does. A failure is the
    {!Eio.Io} error the read raises. *)
