(** Exact kernel metadata retained by raw Unix and classified Eio errors. *)

val suite : string * unit Alcotest.test_case list
(** [suite] checks Eio_unix.Err.v's retained tuple and absent metadata. *)
