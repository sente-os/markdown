type t = {
  now : Format.t;
  before : Format.t list;
  after : Format.t list;
  typing : bool;
}

let start now = { now; before = []; after = []; typing = false }
let now t = t.now

let changed state t =
  { now = state; before = t.now :: t.before; after = []; typing = false }

(* Whether [state] goes on with the word being typed or erased at the caret:
   a byte or a letter's few more or fewer, none of them a space. *)
let goes_on (state : Format.t) (now : Format.t) =
  let grown = String.length state.text - String.length now.text in
  let same_word c = not (Char.equal c ' ' || Char.equal c '\n') in
  Int.abs grown <= 4
  && state.from = state.upto && now.from = now.upto
  && state.from - now.from = grown
  && (grown < 0
     ||
     let typed = String.sub state.text now.from grown in
     String.for_all same_word typed)

let typed (state : Format.t) t =
  if String.equal state.text t.now.text then
    (* Only the caret moved: what is typed elsewhere is another state. *)
    if state.from = t.now.from && state.upto = t.now.upto then t
    else { t with now = state; typing = false }
  else if t.typing && goes_on state t.now then
    { t with now = state; after = [] }
  else { (changed state t) with typing = true }

let undo t =
  match t.before with
  | [] -> None
  | now :: before ->
      Some { now; before; after = t.now :: t.after; typing = false }

let redo t =
  match t.after with
  | [] -> None
  | now :: after ->
      Some { now; before = t.now :: t.before; after; typing = false }
