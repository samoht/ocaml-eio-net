module Frame = Frame
module Stream = Stream
module Local = Local
module Interface = Interface

let backend_unix_error = function
  | Eio_unix.Unix_error (errno, call, arg) -> Some (errno, call, arg)
  | _ -> None

let unix_error = function
  | Unix.Unix_error (errno, call, arg) -> Some (errno, call, arg)
  | Eio.Io
      ( ( Eio.Exn.X backend
        | Eio.Exn.Not_available backend
        | Eio.Fs.E
            ( Already_exists backend
            | Not_found backend
            | Permission_denied backend )
        | Eio.Net.E
            (Connection_reset backend | Connection_failure (Refused backend)) ),
        _ ) ->
      backend_unix_error backend
  | _ -> None
