module Git = Mgit_unix
module Object = Mgit.Object
module Commit = Object.Commit
module User = Object.User

type entry = {
    hex: string
  ; parents: string list
  ; commit: Commit.t
  ; date: int
  ; subject: string
}

let utf8_length str =
  let len = ref 0 in
  let fn chr = if Char.code chr land 0xc0 <> 0x80 then incr len in
  String.iter fn str; !len

let utf8_prefix str n =
  let len = String.length str in
  let rec go idx count =
    if idx >= len then len
    else if Char.code str.[idx] land 0xc0 <> 0x80 then
      if count = n then idx else go (idx + 1) (count + 1)
    else go (idx + 1) count
  in
  String.sub str 0 (go 0 0)

let fit str n =
  let len = utf8_length str in
  if len <= n then str ^ String.make (n - len) ' '
  else if n <= 0 then ""
  else utf8_prefix str (n - 1) ^ "…"

let sanitize str =
  let fn = function '\t' -> ' ' | chr when chr < ' ' -> ' ' | chr -> chr in
  String.map fn str

let subject_of commit =
  match commit.Commit.message with
  | None -> ""
  | Some msg ->
      let msg = String.trim msg in
      let line =
        match String.index_opt msg '\n' with
        | Some idx -> String.sub msg 0 idx
        | None -> msg
      in
      sanitize line

let short_date (secs, tz) =
  let tz_offset_s = Option.value ~default:0 tz * 60 in
  let some t =
    let (y, m, d), ((hh, mm, _), _) = Ptime.to_date_time ~tz_offset_s t in
    Fmt.str "%04d-%02d-%02d %02d:%02d" y m d hh mm
  in
  Ptime.of_float_s (float_of_int secs)
  |> Option.fold ~none:"????-??-?? ??:??" ~some

module Queue = Set.Make (struct
  type t = int * int

  let compare (d0, i0) (d1, i1) =
    match Int.compare d1 d0 with 0 -> Int.compare i0 i1 | n -> n
end)

let entries_of_history commits =
  let entries =
    List.map
      (fun commit ->
        let hex = Object.hex_of_uid (Commit.digest commit) in
        let parents = List.map Object.hex_of_uid commit.Commit.parents in
        let date = fst commit.Commit.committer.User.date in
        { hex; parents; commit; date; subject= subject_of commit })
      commits
    |> Array.of_list
  in
  let index = Hashtbl.create (Array.length entries) in
  Array.iteri (fun idx e -> Hashtbl.replace index e.hex idx) entries;
  let children = Array.make (Array.length entries) 0 in
  let parents_of e = List.filter_map (Hashtbl.find_opt index) e.parents in
  Array.iter
    (fun e ->
      List.iter (fun p -> children.(p) <- children.(p) + 1) (parents_of e))
    entries;
  let queue = ref Queue.empty in
  Array.iteri
    (fun idx e ->
      if children.(idx) = 0 then queue := Queue.add (e.date, idx) !queue)
    entries;
  let rec go acc =
    match Queue.min_elt_opt !queue with
    | None -> List.rev acc
    | Some ((_, idx) as elt) ->
        queue := Queue.remove elt !queue;
        let e = entries.(idx) in
        let fn p =
          children.(p) <- children.(p) - 1;
          if children.(p) = 0 then
            queue := Queue.add (entries.(p).date, p) !queue
        in
        List.iter fn (parents_of e);
        go (e :: acc)
  in
  go []

type cell = { glyph: string; color: Fmt.style }

let colors : Fmt.style array =
  [| `Red; `Green; `Yellow; `Blue; `Magenta; `Cyan |]

let color_of idx = colors.(idx mod Array.length colors)

let find lanes hex =
  let rec go idx =
    if idx >= Array.length lanes then None
    else if lanes.(idx) = Some hex then Some idx
    else go (idx + 1)
  in
  go 0

let free lanes ~except =
  let rec go idx =
    if idx >= Array.length lanes then None
    else if lanes.(idx) = None && idx <> except then Some idx
    else go (idx + 1)
  in
  go 0

let trim lanes =
  let len = ref (Array.length lanes) in
  while !len > 0 && lanes.(!len - 1) = None do
    decr len
  done;
  Array.sub lanes 0 !len

let hdopt lst = match List.hd lst with
  | x -> Some x | exception _ -> None

let graph entries =
  let lanes = ref [||] in
  let row e =
    let above = !lanes in
    let above, i =
      match find above e.hex with
      | Some i -> (above, i)
      | None -> (
          match free above ~except:(-1) with
          | Some i -> (above, i)
          | None -> (Array.append above [| None |], Array.length above))
    in
    let below = ref (Array.copy above) in
    let joins = ref [] in
    Array.iteri
      (fun j lane ->
        if j <> i && lane = Some e.hex then begin
          joins := j :: !joins;
          !below.(j) <- None
        end)
      above;
    !below.(i) <- hdopt e.parents;
    let forks = ref [] in
    let fork parent =
      match find !below parent with
      | Some k -> if k <> i then forks := k :: !forks
      | None ->
          let k =
            match free !below ~except:i with
            | Some k -> k
            | None ->
                let k = Array.length !below in
                below := Array.append !below [| None |];
                k
          in
          !below.(k) <- Some parent;
          forks := k :: !forks
    in
    (match e.parents with _ :: rest -> List.iter fork rest | [] -> ());
    let connected = i :: (!joins @ !forks) in
    let lo = List.fold_left min i connected in
    let hi = List.fold_left max i connected in
    let width = max (Array.length above) (Array.length !below) in
    let up j = j < Array.length above && above.(j) <> None in
    let down j = j < Array.length !below && !below.(j) <> None in
    let cells = ref [] in
    for j = 0 to width - 1 do
      let glyph =
        if j = i then if List.length e.parents > 1 then "◎" else "●"
        else if List.mem j connected then
          match (j > i, up j, down j) with
          | true, true, true -> "┤"
          | true, true, false -> "┘"
          | true, false, _ -> "┐"
          | false, true, true -> "├"
          | false, true, false -> "└"
          | false, false, _ -> "┌"
        else if j > lo && j < hi then if up j && down j then "┼" else "─"
        else if up j && down j then "│"
        else " "
      in
      let color =
        if j > lo && j < hi && glyph = "─" then color_of hi else color_of j
      in
      let link = if j >= lo && j < hi then "─" else " " in
      let link_color = if j < i then color_of lo else color_of hi in
      cells := { glyph= link; color= link_color } :: { glyph; color } :: !cells
    done;
    lanes := trim !below;
    List.rev !cells
  in
  List.map (fun e -> (e, row e)) entries

let pp_cell ppf { glyph; color } = Fmt.(styled color string) ppf glyph

let pp_row ppf (e, cells) =
  let author = e.commit.Commit.author in
  Fmt.pf ppf "%s %a %a%s"
    (short_date author.User.date)
    Fmt.(styled `Bold string)
    (fit (sanitize author.User.name) 18)
    Fmt.(list ~sep:nop pp_cell)
    cells e.subject

let error_msgf fmt = Fmt.kstr (fun msg -> Error (`Msg msg)) fmt

let run _quiet git =
  match Git.history git with
  | [] -> error_msgf "No commit from the given block-device"
  | commits ->
      let rows = graph (entries_of_history commits) in
      List.iter (Fmt.pr "%a\n" pp_row) rows;
      Fmt.pr "%!";
      Ok ()

open Cmdliner
open Mgit_cli

let term =
  let open Term in
  const run $ setup_logs $ setup_git |> term_result ~usage:false

let cmd =
  let doc = "Show the history of the current branch (as $(b,tig) does)." in
  let man =
    [
      `P
        "Shows the commits of the branch, the most recent first, with a graph \
         of their ancestry: the date, the author and the subject of each \
         commit."
    ]
  in
  let info = Cmd.info ~doc ~man "log" in
  Cmd.v info term
