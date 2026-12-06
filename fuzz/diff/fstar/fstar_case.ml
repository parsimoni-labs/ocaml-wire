type proof = Refuse of string | Prove of string list

type case = {
  prefix : string;
  ocaml : (string * proof) list;
  oxcaml : (string * proof) list;
}

module type INDEX = sig
  val cases : (string * case) list
  val refused : (string * string) list
end
