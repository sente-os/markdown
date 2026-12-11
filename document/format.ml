type t = { text : string; from : int; upto : int }
type paragraph = Text | Heading of int | Bullets | Numbers | Tasks | Quote

let sub text from upto = String.sub text from (upto - from)

(* [text] with its bytes from [from] up to [upto] replaced. *)
let replace text from upto by =
  sub text 0 from ^ by ^ sub text upto (String.length text)

let is_space c = Char.equal c ' ' || Char.equal c '\t' || Char.equal c '\n'

(* A letter, a digit, or a byte of one past ASCII. *)
let is_word c =
  match c with
  | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '\'' | '\x80' .. '\xff' -> true
  | _ -> false

(* The selection without the spaces at its ends, or the caret's word. *)
let meant { text; from; upto } =
  let size = String.length text in
  if from = upto then
    let rec back i =
      if i > 0 && is_word text.[i - 1] then back (i - 1) else i
    in
    let rec on i = if i < size && is_word text.[i] then on (i + 1) else i in
    (back from, on upto)
  else
    let rec on i = if i < upto && is_space text.[i] then on (i + 1) else i in
    let from' = on from in
    let rec back i =
      if i > from' && is_space text.[i - 1] then back (i - 1) else i
    in
    (from', back upto)

let delimiter : Source.mark -> string = function
  | Bold -> "**"
  | Italic -> "*"
  | Struck -> "~~"
  | Code -> "`"

(* A line's mark, as where what follows it starts. *)
type start = { indent : int; kind : paragraph; content : int }

let line_start text at =
  match String.rindex_from_opt text (at - 1) '\n' with
  | Some i -> i + 1
  | None -> 0
  | exception Invalid_argument _ -> 0

let line_end text at =
  match String.index_from_opt text at '\n' with
  | Some i -> i
  | None -> String.length text

let starts_with text at prefix =
  at + String.length prefix <= String.length text
  && String.equal (String.sub text at (String.length prefix)) prefix

(* What the line that starts at [at] is. *)
let start text at =
  let ends = line_end text at in
  let rec while_ is i =
    if i < ends && is text.[i] then while_ is (i + 1) else i
  in
  let indent = while_ (fun c -> Char.equal c ' ' || Char.equal c '\t') at in
  let found kind content =
    { indent = indent - at; kind; content = Int.min ends content }
  in
  let spaced i = i >= ends || Char.equal text.[i] ' ' in
  let signs = while_ (Char.equal '#') indent in
  let digits = while_ (function '0' .. '9' -> true | _ -> false) indent in
  let is_bullet =
    indent < ends && String.contains "-*+" text.[indent] && spaced (indent + 1)
  in
  let is_task =
    is_bullet
    && List.exists (starts_with text (indent + 2)) [ "[ ]"; "[x]"; "[X]" ]
    && spaced (indent + 5)
  in
  let is_number =
    digits > indent && digits < ends
    && String.contains ".)" text.[digits]
    && spaced (digits + 1)
  in
  if signs > indent && signs - indent <= 6 && spaced signs then
    found (Heading (signs - indent)) (signs + 1)
  else if is_task then found Tasks (indent + 6)
  else if is_bullet then found Bullets (indent + 2)
  else if is_number then found Numbers (digits + 2)
  else if indent < ends && Char.equal text.[indent] '>' then
    found Quote
      (if indent + 1 < ends && spaced (indent + 1) then indent + 2
       else indent + 1)
  else found Text indent

let is_marked mark { text; from; upto } =
  Option.is_some (Source.marked text mark ~from ~upto)

(* The lines of the selection, as where each starts: with the last only as
   far as it is selected. *)
let selected_lines text ~from ~upto =
  let rec next at found =
    let ends = line_end text at in
    if ends + 1 < upto then next (ends + 1) (at :: found)
    else List.rev (at :: found)
  in
  next (line_start text from) []

let wrap d { text; from; upto } =
  let n = String.length d in
  (* Each line on its own, as no mark goes past its paragraph. *)
  let pieces =
    List.filter_map
      (fun at ->
        let first = Int.max from (start text at).content in
        let last = Int.min upto (line_end text at) in
        let first, last =
          if first < last then meant { text; from = first; upto = last }
          else (first, first)
        in
        if first < last then Some (first, last) else None)
      (selected_lines text ~from ~upto)
  in
  match pieces with
  | [] ->
      {
        text = replace text from upto (d ^ d);
        from = from + n;
        upto = from + n;
      }
  | (first, _) :: _ ->
      let text, last =
        List.fold_left
          (fun (text, _) (first, last) ->
            (replace text first last (d ^ sub text first last ^ d), last))
          (text, upto) (List.rev pieces)
      in
      let last = match List.rev pieces with (_, l) :: _ -> l | [] -> last in
      {
        text;
        from = first + n;
        upto = last + (n * ((2 * List.length pieces) - 1));
      }

let mark mark t =
  match Source.marked t.text mark ~from:t.from ~upto:t.upto with
  | Some ({ from; upto; look = _ }, n) ->
      let inside = sub t.text (from + n) (upto - n) in
      let moved at = Int.max from (Int.min (upto - (2 * n)) (at - n)) in
      {
        text = replace t.text from upto inside;
        from = moved t.from;
        upto = moved t.upto;
      }
  | None ->
      let caret = t.from = t.upto in
      let from, upto = meant t in
      let wrapped = wrap (delimiter mark) { t with from; upto } in
      (* A word marked without selecting it leaves its caret where it was. *)
      if caret && from < upto then
        let at = t.from + String.length (delimiter mark) in
        { wrapped with from = at; upto = at }
      else wrapped

let paragraph { text; from; _ } = (start text (line_start text from)).kind

let same_kind a b =
  match (a, b) with
  | Text, Text
  | Bullets, Bullets
  | Numbers, Numbers
  | Tasks, Tasks
  | Quote, Quote ->
      true
  | Heading n, Heading m -> n = m
  | (Text | Heading _ | Bullets | Numbers | Tasks | Quote), _ -> false

let prefix kind place =
  match kind with
  | Text -> ""
  | Heading n -> String.make n '#' ^ " "
  | Bullets -> "- "
  | Numbers -> Int.to_string (place + 1) ^ ". "
  | Tasks -> "- [ ] "
  | Quote -> "> "

let make kind ({ text; from; upto } as t) =
  let kind = if same_kind kind (paragraph t) then Text else kind in
  let starts = selected_lines text ~from ~upto in
  let several = match starts with _ :: _ :: _ -> true | [] | [ _ ] -> false in
  (* Blank lines between the selection's are left so. *)
  let lines =
    List.filter
      (fun at ->
        (not several)
        || not (String.equal (String.trim (sub text at (line_end text at))) ""))
      starts
  in
  let _, edits =
    List.fold_left_map
      (fun place at ->
        let s = start text at in
        (place + 1, (at + s.indent, s.content, prefix kind place)))
      0 lines
  in
  (* Where a byte of the text is after the edits: one in a mark replaced is
     past the mark that takes its place. *)
  let moved byte =
    List.fold_left
      (fun shift (first, last, by) ->
        if byte >= last then shift + String.length by - (last - first)
        else if byte >= first then shift + (first + String.length by - byte)
        else shift)
      0 edits
    + byte
  in
  let changed =
    List.fold_left
      (fun text (first, last, by) -> replace text first last by)
      text (List.rev edits)
  in
  { text = changed; from = moved from; upto = moved upto }

let link { text; from; upto } =
  let shown = if from = upto then "text" else sub text from upto in
  let address = "https://" in
  let made = replace text from upto (Printf.sprintf "[%s](%s)" shown address) in
  if from = upto then
    { text = made; from = from + 1; upto = from + 1 + String.length shown }
  else
    let at = from + String.length shown + 3 in
    { text = made; from = at; upto = at + String.length address }

let image ~file { text; from; upto } =
  let address =
    if String.exists is_space file then "<" ^ file ^ ">" else file
  in
  let made = Printf.sprintf "![%s](%s)" (sub text from upto) address in
  let at = from + String.length made in
  { text = replace text from upto made; from = at; upto = at }

let table { text; from; upto = _ } =
  let first = "Heading" in
  let made =
    "| " ^ first
    ^ " | Heading |\n| ------- | ------- |\n| Cell    | Cell    |\n"
  in
  let starts = line_start text from and ends = line_end text from in
  let blank = String.equal (String.trim (sub text starts ends)) "" in
  let at = if blank then starts else ends in
  (* A table needs a blank line before it, and one after. *)
  let before =
    if not blank then "\n\n"
    else if starts > 1 && not (Char.equal text.[starts - 2] '\n') then "\n"
    else ""
  in
  let after = if ends < String.length text then "" else "\n" in
  let into = at + String.length before + 2 in
  {
    text = replace text at (if blank then ends else at) (before ^ made ^ after);
    from = into;
    upto = into + String.length first;
  }

let entered ~before t =
  let size = String.length before.text in
  let typed_enter =
    before.from = before.upto && t.from = t.upto
    && t.from = before.from + 1
    && String.length t.text = size + 1
    && Char.equal t.text.[before.from] '\n'
    && String.equal (sub t.text 0 before.from) (sub before.text 0 before.from)
  in
  if not typed_enter then t
  else
    let at = line_start before.text before.from in
    let s = start before.text at in
    if before.from < s.content then t
    else if
      String.equal (String.trim (sub before.text s.content before.from)) ""
      && before.from = line_end before.text at
    then
      match s.kind with
      | Bullets | Numbers | Tasks | Quote ->
          { text = replace t.text at t.from ""; from = at; upto = at }
      | Text | Heading _ -> t
    else
      let indent = sub before.text at (at + s.indent) in
      let marker = sub before.text (at + s.indent) s.content in
      let next =
        match s.kind with
        | Text | Heading _ -> None
        | Bullets | Quote -> Some marker
        | Tasks -> Some (String.sub marker 0 2 ^ "[ ] ")
        | Numbers ->
            let digits = String.length marker - 2 in
            Option.map
              (fun n ->
                Int.to_string (n + 1) ^ sub marker digits (String.length marker))
              (int_of_string_opt (String.sub marker 0 digits))
      in
      Option.fold next ~none:t ~some:(fun next ->
          let into = indent ^ next in
          let at = t.from + String.length into in
          { text = replace t.text t.from t.from into; from = at; upto = at })
