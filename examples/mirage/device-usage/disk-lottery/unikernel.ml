open Lwt.Infix
module Log = (val Logs.src_log Logs.default : Logs.LOG)

module Main (Disk : Mirage_block.S) = struct
  let write_state disk info sector state =
    let buf = Cstruct.create info.Mirage_block.sector_size in
    Lotto.marshal buf state;
    Disk.write disk sector [ buf ] >>= fun r ->
    match r with
    | Ok () -> Lwt.return_unit
    | Error e ->
        Log.err (fun m -> m "Error writing new state: %a" Disk.pp_write_error e);
        exit 6

  let read_state disk info sector =
    let buf = Cstruct.create info.Mirage_block.sector_size in
    Disk.read disk sector [ buf ] >|= fun r ->
    (match r with
    | Ok () -> ()
    | Error e ->
        Log.err (fun m -> m "Error reading: %a" Disk.pp_error e);
        exit 6);
    match Lotto.unmarshal buf with
    | Ok state -> state
    | Error (`Msg e) ->
        Log.err (fun m -> m "Error reading state: %s" e);
        exit 6

  let play disk info sector =
    read_state disk info sector >>= fun state ->
    let draw = String.get_int32_be (Mirage_crypto_rng.generate 4) 0 in
    let game, state = Lotto.play state draw in
    Log.app (fun m -> m "%a" Lotto.pp_game game);
    Log.info (fun m -> m "Saving new game state...");
    write_state disk info sector state >|= fun () ->
    Log.info (fun m -> m "Done!");
    Log.app (fun m -> m "Thank you for playing! Exiting...")

  let reset_game disk info sector =
    write_state disk info sector Lotto.initial_state

  let reset_all_games disk info =
    let rec loop sector =
      if sector < info.Mirage_block.size_sectors then
        reset_game disk info sector >>= fun () -> loop (Int64.succ sector)
      else Lwt.return_unit
    in
    loop 0L

  let start ~reset_all ~slot ~reset disk =
    Disk.get_info disk >>= fun info ->
    if info.sector_size < Lotto.len then (
      Log.err (fun m ->
          m "Sector size %d is too short for storing lottery data!"
            info.sector_size);
      exit 5);
    if slot < 0L || slot >= info.size_sectors then (
      Log.err (fun m -> m "Invalid sector %Ld" slot);
      exit 5);
    if reset_all then
      reset_all_games disk info >|= fun () ->
      Log.app (fun m -> m "All %Ld game slots reset." info.size_sectors)
    else if reset then
      reset_game disk info slot >|= fun () ->
      Log.app (fun m -> m "Reset game slot %Ld." slot)
    else play disk info slot
end
