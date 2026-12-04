let linked = true

let case ?(outputs = []) ?(names = []) id =
  {
    Diff_rust.id;
    outputs;
    full = [];
    selected = [];
    checks = false;
    fixed = true;
    setters = [];
    names;
  }

let validate ~id = Diff_rust.validate (case id)
let decode ~id = Diff_rust.decode (case id)
let encode ~id = Diff_rust.encode (case id)
let check ~id ~outputs ~names = Diff_rust.check (case ~outputs ~names id)
let set ~id = Diff_rust.set (case id)

let scans ~id ~outputs =
  let m = case id in
  [
    Diff_rust.fold_ops m 0 ("fold", outputs);
    Diff_rust.fold_ops ~for_each:true m 0 ("fold", outputs);
  ]
