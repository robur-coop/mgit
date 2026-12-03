module Git = Mgit_unix

let ( let* ) = Result.bind
let ( let@ ) finally fn = Fun.protect ~finally fn

let run _quiet git message path =
  Miou_unix.run @@ fun () ->
  let@ () = Git.Flow.daemon (Git.context git) in
  let result =
    Git.change_and_push git ?message @@ fun git -> Git.remove git path
  in
  let* () = Result.join result in
  let uid = Git.commit git |> Option.get in
  match uid with
  | `Clean uid ->
      Fmt.pr "%s\n%!" (Mgit.uid_to_hex uid);
      Ok ()
  | `Dirty uid ->
      Fmt.pr "~%s\n%!" (Mgit.uid_to_hex uid);
      Ok ()

open Cmdliner
open Mgit_cli

let message =
  let doc = "The message of the commit." in
  let open Arg in
  value & opt (some string) None & info [ "m" ] ~doc ~docv:"STRING"

let term =
  let open Term in
  const run
  $ setup_logs
  $ setup_git
  $ message
  $ Mgit_cli.entry
  |> map (Result.map_error (msgf "%a" Mgit.pp_error))
  |> term_result ~usage:false

let cmd =
  let doc = "Remove a specific entry from the given Git repository" in
  let man = [] in
  let info = Cmd.info ~doc ~man "remove" in
  Cmd.v info term
