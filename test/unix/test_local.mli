(** Unix local-socket cases. *)

val suite : string * unit Alcotest.test_case list
(** [suite] checks connection paths, listener modes, release and descriptors. *)
