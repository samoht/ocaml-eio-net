(** Unix-domain sockets.

    {!connect} and {!listen} take a socket's path. A path that is longer than an
    address holds is reached from the directory that holds it, whose descriptor
    resolves the socket's name, so a path of any length works. A file {!listen}
    makes, a socket or its lock, is reached from that directory; no function
    here changes the working directory of the process or its umask. *)

val max_path_length : int
(** [max_path_length] is the longest path, in bytes, a Unix-domain socket
    address holds: the size of [sun_path] less its terminating NUL, 103 on macOS
    and 107 on Linux. [Eio.Net.connect ~sw net (`Unix path)] refuses a longer
    path with [ENAMETOOLONG]; {!connect} and {!listen} reach one through its
    directory. *)

val connect :
  ?wait:bool ->
  sw:Eio.Switch.t ->
  net:[> [ `Generic | `Unix ] Eio.Net.ty ] Eio.Resource.t ->
  Fpath.t ->
  [ `Unix_fd | Eio_unix.Net.stream_socket_ty ] Eio.Resource.t
(** [connect ~wait ~sw ~net path] connects to the Unix-domain stream socket at
    [path], whatever its length. A path an address holds, {!max_path_length}
    bytes at most, is connected by that address, so the caller needs only to
    search the directory that holds the socket, not to read it. A longer one is
    reached by its base name from that directory, opened for reading, as Git's
    unix-socket.c reaches it by changing into it: on macOS that directory is
    made the working directory of the connecting thread alone
    ([pthread_fchdir_np]), on FreeBSD the connection is made with
    [connectat(2)], and on Linux through the short link
    [/proc/self/fd/<dir>/<name>]. [net] is the host's network, whose authority a
    socket of the host needs: an in-memory network does not have the type.

    A base name that is a symbolic link is refused with [Eio.Fs.Symlink], as
    {!Eio.Path.open_in} [~follow:false] refuses one. It is checked before the
    connect, which follows a link, so one who can write the directory can swap a
    link in between and have this process connect, with its own credentials, to
    a socket outside the directory. macOS gives no descriptor of a socket's file
    to connect through, and the window is left open on every system: [connect]
    is for a directory no untrusted user writes. The base name must fit an
    address: {!max_path_length} bytes on macOS and FreeBSD, and on Linux
    {!max_path_length} less the length of the [/proc/self/fd/<dir>/] prefix; a
    longer one is refused with [ENAMETOOLONG]. On a Linux system with no [/proc]
    mounted, the link does not resolve and the connect fails as a missing socket
    does, with [Eio.Fs.Not_found]. Other systems refuse with [ENOSYS]. A failure
    is the {!Eio.Io} error {!Eio.Net.connect} raises: a missing socket or
    directory is [Eio.Fs.Not_found], a socket nobody listens on
    [Eio.Net.Connection_failure (Refused _)]. The connection keeps the Unix
    platform's type, so that it passes descriptors ({!Eio_unix.Net.send_msg}).

    While the listener's backlog is full, a connect on Linux waits for room,
    trying again after a pause of at most 0.1 seconds, and a cancellation, such
    as one from {!Eio.Time.with_timeout}, ends the wait. With [wait] [false]
    (defaults to [true]) it does not wait: it raises the error connect(2)
    answers at once, [EAGAIN], unclassified. macOS and FreeBSD refuse it at once
    with [Eio.Net.Connection_failure (Refused _)], as connect(2) refuses it
    there.

    @raise Invalid_argument
      if [path] names no file (["/"], or a base name of ["."] or [".."]). *)

val listen :
  ?replace:bool ->
  sw:Eio.Switch.t ->
  net:[> [ `Generic | `Unix ] Eio.Net.ty ] Eio.Resource.t ->
  backlog:int ->
  perm:int ->
  Fpath.t ->
  [ `Unix_fd | Eio_unix.Net.listening_socket_ty ] Eio.Resource.t
(** [listen ~replace ~sw ~net ~backlog ~perm path] is a stream socket listening
    at [path], whatever its length, whose file has the permission bits [perm]
    from the moment a peer can reach it. The directory that holds [path] is
    opened for reading, and [net] is the host's network. The socket is bound and
    given its mode in a directory of its own, made in that one and that no other
    user can enter, and it listens before it is linked to [path]'s base name;
    the process's umask is neither read nor changed. On Linux the bind goes
    through [/proc], as {!connect} does, and other systems refuse it with
    [ENOSYS], as they refuse {!connect}.

    The listener claims [path] with an exclusive [flock(2)] on the regular file
    [path.lock] beside it, made with mode [0o600] if missing and left in place,
    and opened without following a symbolic link. It takes the lock before it
    examines [path] and holds it until its release has removed [path] and closed
    the socket, so a second [listen] of [path] fails while the first lives, even
    once [path] itself is gone.

    A file already at [path] is kept and the listen fails with [EADDRINUSE],
    unclassified, as bind(2) fails. When [replace] is [true] (defaults to
    [false]) a socket there is removed and replaced if nobody listens on it: an
    immediate connect is refused. A listener that answers, or whose backlog is
    full on Linux, keeps the socket, and so does one whose state the connect
    does not establish; macOS and FreeBSD refuse a connect to a full backlog as
    they refuse one nobody listens on, so there a listener whose backlog is full
    and that did not claim [path] through [listen] is taken for gone. A file of
    any other kind, a symbolic link included, is always kept. Releasing [sw]
    closes the socket and removes [path] while it is still that socket's file.
    Each is checked before the name is removed, so one who can write the
    directory can swap another file in between, which is then removed in its
    place. unlinkat(2) acts on the name and follows no link, so that is only a
    name the writer could itself remove: no file outside the directory is
    reached. A failure is an {!Eio.Io} error, made by {!Eio_unix.Err.v}: a file
    in the way, a lock another listener holds and a [path.lock] that is not a
    regular file are [EADDRINUSE].

    {!Eio.Net.listening_addr} is [`Unix p], with [p] the path [path] names,
    which may be longer than {!max_path_length}. The kernel knows the socket
    only by the name it was bound at in its private directory, so that name,
    which reaches nothing, is what a client's getpeername(2) reports. Its
    connections keep the Unix platform's type, so that they pass descriptors
    ({!receive}).

    @raise Invalid_argument as {!connect} does. *)

val claim : Fpath.t -> Fpath.t
(** [claim path] is [path.lock], the file on which {!listen} and
    {!bind_datagram} hold the exclusive [flock(2)] that claims [path]. The lock
    is held for as long as the socket lives, whether or not [path] itself still
    exists, so a successor that waits for the lock waits for the end of the
    claim. *)

val bind_datagram :
  ?replace:bool ->
  sw:Eio.Switch.t ->
  perm:int ->
  Fpath.t ->
  [ `Unix_fd | Eio_unix.Net.datagram_socket_ty ] Eio.Resource.t
(** [bind_datagram ~replace ~sw ~perm path] is a datagram socket bound at [path]
    itself, so that the source address a receiver of its datagrams reads is
    [path], which reaches it. Its name is claimed as {!listen} claims a
    listener's: the exclusive [flock(2)] on {!claim} [path] is held from before
    [path] is examined until the release of [sw] has removed [path], while it is
    still that socket's file, and closed the socket. A file already at [path] is
    kept and the bind fails with [EADDRINUSE], unclassified, unless [replace] is
    [true] (defaults to [false]) and it is a socket nobody is bound to: an
    immediate connect is refused.

    bind(2) makes the socket's file with the modes the process's umask leaves,
    and [perm] is set on it at once: in between, a peer the umask admits can
    send to it. The process's umask is neither read nor changed. A path longer
    than {!max_path_length} is refused with [ENAMETOOLONG], since no address
    would reach the socket. A failure is an {!Eio.Io} error, made by
    {!Eio_unix.Err.v}.

    @raise Invalid_argument as {!connect} does. *)

val receive :
  sw:Eio.Switch.t ->
  max_fds:int ->
  max_length:int ->
  [> `Platform of [> `Unix ] | `Socket | `Stream ] Eio.Resource.t ->
  (string * Eio_unix.Fd.t list, [ `Too_long ]) result
(** [receive ~sw ~max_fds ~max_length flow] is the message its peer wrote on
    [flow] up to its end of sending, and the descriptors sent with it, at most
    [max_fds] of them, attached to [sw]; the system closes any more. A peer that
    writes more than [max_length] bytes is [Error `Too_long], read no further,
    and the descriptors it sent are closed. A failure of the socket is the
    {!Eio.Io} error its read raises. *)
