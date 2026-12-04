let linked = false
let unlinked () = invalid_arg "Next_bridge: the Rust crate is not linked"
let validate ~id:_ _ _ = unlinked ()
let decode ~id:_ _ _ = unlinked ()
let encode ~id:_ _ _ _ = unlinked ()
let check ~id:_ ~outputs:_ ~names:_ _ _ = unlinked ()
let set ~id:_ _ _ _ = unlinked ()
let scans ~id:_ ~outputs:_ = unlinked ()
