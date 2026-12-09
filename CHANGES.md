## Unreleased

### Breaking

- `Eio_net_unix.Local.connect` and `Local.listen` take an `Fpath.t` in place of an Eio path. `connect` takes the platform its flow keeps (`Generic` or `Unix`), and `connect_now` replaces `~wait:false`. `listen` drops `~net` and `?replace`: it always replaces a socket nobody listens on. `max_path_length` is `max_length`, and `receive` takes `~max` (#28)

### Changed

- `Eio_net_unix.Local.listen` listens at the sibling `path.bind` before rename(2) gives it `path`, so a peer that connects as soon as `path` appears reaches a listener. The bind runs under a umask of `lnot perm`, which a file another thread creates meanwhile also takes (#28)

### Added

- `Eio_net_addr.string_of_datagram` and `datagram_of_string` give a datagram address a byte form that two equal addresses share, to key a table of peers (#22)
- `Eio_net_mem` shares an address among UDP sockets that all set `reuse_port`, handing each datagram to the member its source port picks, so a test can run a server over several sockets of one address (#23)
- `Eio_net.Accept.waiting` runs a handler's wait, a long poll's say, with its connection not counted among the loop's `max_connections`, so connections that wait do not stop it serving others (#24)
- `Eio_net.Progress.restart` makes a transfer's next move start its window, so a response read after local work is timed from its first byte (#25)
- `Eio_net_unix.unix_error` reads the errno, operation and argument a raw `Unix.Unix_error` or an Eio error keeps, so a caller can tell one kernel error from another (#26)
- `Eio_net_chaos.Listener.lagging` ends a cancelled accept late, as eio_linux does, so a test meets the race between a server's stop and its accept loop that eio_posix and the mock backend hide (#27)
- `Eio_net_unix.Local.bind_datagram` binds a datagram socket at its path under the name claim `listen` takes, so a receiver can answer the source address it reads, and `Local.claim` names that claim's lock file so a successor can await its release (#28)
- `Eio_net_unix.Local.max_backlog` asks listen(2) for the host's most, and `Local.read` and `Local.write` use a received descriptor without leaving it non-blocking (#28)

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
