(** Unix adapters for frame channels, stream writes, sockets and the host's
    interface addresses. *)

module Frame = Frame
(** Frame channels over Unix datagram descriptors. *)

module Stream = Stream
(** Stream writes offloaded to a systhread. *)

module Local = Local
(** Unix-domain stream sockets. *)

module Interface = Interface
(** Interface addresses and their changes. *)

val unix_error : exn -> (Unix.error * string * string) option
(** [unix_error exn] is the kernel error, operation and argument retained by a
    raw {!Unix.Unix_error} or by {!Eio_unix.Err.v} inside an {!Eio.Io} error. It
    reads both unclassified and classified filesystem and network errors.

    [None] means [exn] carries no Unix backend metadata. Some classifications
    discard that metadata: for example, ELOOP and EMLINK both become
    [Eio.Fs.Symlink], with no operation or argument to recover. *)
