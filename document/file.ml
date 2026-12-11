type t = { text : string; returns : bool; marked : bool }

let empty = { text = ""; returns = false; marked = false }
let mark = "\xef\xbb\xbf"

let of_bytes bytes =
  if String.contains bytes '\000' || not (String.is_valid_utf_8 bytes) then
    Error `Not_text
  else
    let marked = String.starts_with ~prefix:mark bytes in
    let start = if marked then String.length mark else 0 in
    let text = String.sub bytes start (String.length bytes - start) in
    let lines = String.split_on_char '\n' text in
    let last = List.length lines - 1 in
    let returned line = String.ends_with ~suffix:"\r" line in
    (* Only where every line does, as no mix of the two could be kept. *)
    let returns =
      last > 0
      && List.for_all Fun.id
           (List.mapi (fun i line -> i = last || returned line) lines)
    in
    let bare i line =
      if returns && i < last then String.sub line 0 (String.length line - 1)
      else line
    in
    Ok { text = String.concat "\n" (List.mapi bare lines); returns; marked }

let to_bytes { text; returns; marked } =
  let text =
    if returns then String.concat "\r\n" (String.split_on_char '\n' text)
    else text
  in
  if marked then mark ^ text else text

let is_markdown ~type_ path =
  String.starts_with ~prefix:"text/" (String.lowercase_ascii type_)
  && List.mem
       (String.lowercase_ascii (Filename.extension path))
       [ ".md"; ".markdown" ]
