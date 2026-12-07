let within seconds f = Eio.Fiber.first (fun () -> Some (f ())) (fun () -> Eio_unix.sleep seconds; None)
let request = 60.
let file = 600.
let long_poll_margin = 30.
let agent = 120.
let release_at_stop = 5.
let stall = 60.
let git_ceiling = 3600.
