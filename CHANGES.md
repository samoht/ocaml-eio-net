## Unreleased

### Breaking

- `Eio_net_unix.Local.connect` and `Local.listen` take an `Fpath.t` rather than an Eio path. `Local.connect` takes the platform whose capabilities the flow keeps (`Generic` or `Unix`), and connects a path a socket address holds by that address, so a directory the caller may search but not read is no obstacle. `Local.listen` always replaces a socket nobody listens on, and needs no network. `Local.max_path_length` is `Local.max_length`, and `Local.receive` takes `~max` for `~max_length` (#20)
- `Eio_net_unix.Local.listen` binds the socket at the sibling `path.bind` and listens there before rename(2) gives it `path`, under a umask of `lnot perm` for the bind alone. A peer that connects as soon as `path` appears reaches a listener (#20)

### Added

- `Eio_net_unix.Local.connect_now` makes one immediate connect and reports the native errno, a full backlog's `EAGAIN` included (#20)
- `Eio_net_unix.Local.claim` names the lock file whose `flock(2)` claims a socket name, and `Local.bind_datagram` claims a datagram socket's name the same way and binds it at the path itself, so a receiver can answer the source address it reads (#20)
- `Eio_net_unix.Local.max_backlog`, the backlog that asks listen(2) for the host's most, and `Local.write` and `Local.read`, which use a received descriptor and leave its open file description's flags as they were (#20)
- `Eio_net_unix.unix_error` reads the kernel error, operation and argument an exception keeps (#20)
- `Eio_net.Accept.waiting` runs a handler's wait, a long poll's say, with its connection not counted among the loop's `max_connections` (#20)
- `Eio_net.Progress.restart` makes a transfer's next move start its window (#20)
- `Eio_net_addr.string_of_datagram` and `datagram_of_string` give a datagram address a byte form that keys a table of peers (#20)
- `Eio_net_mem` shares an address among UDP sockets that all have `reuse_port`, handing each datagram to the member its source port picks (#20)
- `Eio_net_chaos.Listener.lagging` ends a cancelled accept late, as eio_linux does (#20)

## 0.2.1 (23/11/2026)

### Fixed

- The `cancel` test skips the host network where binding a socket is denied, as in opam's build sandbox on macOS (#19)

## 0.2.0 (23/11/2026)

### Breaking

- `Eio_net_unix.Local.listen ~replace:true` replaces only a socket nobody listens on. A socket a live listener serves is kept and the call fails with `EADDRINUSE`: stop that listener before listening on its path (#12)

### Changed

- `Eio_net_unix.Local.listen` holds a lock on `path.lock`, a file it creates beside the socket and leaves in place. A second listener on the same path fails with `EADDRINUSE` while the first lives (#12)

### Added

- `Eio_net_unix.Local.connect` takes `?wait`: with `~wait:false`, a connect to a full backlog on Linux raises `EAGAIN` at once instead of waiting for room (#8)
- `Eio_net.Socket.classify` tells why the system refused a new socket (no descriptor, no memory, unsupported or denied), from the raw `Unix.Unix_error` eio_posix raises or from an Eio error (#11)
- `Eio_net.Progress.pp_too_slow` formats the `min_rate` and `window` of a `Too_slow` as curl words its low-speed error (#10)
- `Eio_net_chaos.seeded` draws the read and write faults of one end of a connection from a fuzzer's seed, and `by_side` gives the client and the server end a fault function each (#5)
- `Eio_net_chaos.datagram_socket` injects receive faults into a datagram socket the caller made, and `seeded_receives` draws them from a seed (#7)
- `Eio_net_chaos.Listener` tests a listener against its peers. `failing` fails its accepts on cue, `stall` is a peer that connects and then stalls, and `accepted` counts the connections silent peers make it hold (#6)
- `Eio_net_chaos.Fault.Cancel n` cancels a connection's read or write `n` turns of the event loop in. The test fails if a byte reaches the buffer after the cancel, or if a write the cancel stopped sends any (#16)

## 0.1.0 (21/11/2026)

Initial release.
