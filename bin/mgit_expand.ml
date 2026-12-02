module Block = Mgit_unix.Block
module Git = Mgit_unix

let ( let* ) = Result.bind
let msgf fmt = Fmt.kstr (fun msg -> `Msg msg) fmt
let error_msgf fmt = Fmt.kstr (fun msg -> Error (`Msg msg)) fmt
let sector_size = 0x1000

let truncate filename size =
  let current = (Unix.stat filename).Unix.st_size in
  match size with
  | Some size when size > current ->
      Logs.debug (fun m ->
          m "grow %s from %d to %d byte(s)" filename current size);
      begin try Ok (Unix.truncate filename size)
      with Unix.Unix_error (err, _, _) ->
        error_msgf "%s: %s" filename (Unix.error_message err)
      end
  | Some size when size < current ->
      Logs.warn (fun m ->
          m "%s is already bigger (%d byte(s)) than the requested size" filename
            current);
      Ok ()
  | _ -> Ok ()

let run _quiet size filename =
  Miou_unix.run ~domains:0 @@ fun () ->
  let filename = Fpath.to_string filename in
  let* () =
    match size with
    | Some size when size land (sector_size - 1) <> 0 ->
        error_msgf "The given size is not sector-size aligned (%d)" sector_size
    | _ -> Ok ()
  in
  let* () = truncate filename size in
  let* blk = Block.load ~sector_size filename in
  let finally () = Block.close blk in
  Fun.protect ~finally @@ fun () -> Git.expand blk

open Cmdliner
open Mgit_cli

let size =
  let doc =
    "The new size of the block device. If the block device is already bigger, \
     its current size is used."
  in
  let open Arg in
  value & opt (some size) None & info [ "s"; "size" ] ~doc ~docv:"SIZE"

let term =
  let open Term in
  const run
  $ setup_logs
  $ size
  $ filename
  |> map (Result.map_error (msgf "%a" Mgit.pp_error))
  |> term_result ~usage:false

let cmd =
  let doc = "Expand a block device (if needed)." in
  let man =
    [
      `P
        "Grow the block device up to $(i,SIZE) bytes and spread its 3 zones \
         (the temporary buffer and the zones of the generations) over the new \
         space, by keeping the ratio between them. The current generation is \
         kept. Without $(b,--size), the zones are spread over the current size \
         of the file (for instance, after a $(b,truncate -s)). Nothing changes \
         if the zones already cover the whole block device."
    ]
  in
  let info = Cmd.info ~doc ~man "expand" in
  Cmd.v info term
