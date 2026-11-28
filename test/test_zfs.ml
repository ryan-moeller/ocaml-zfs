open Nvpair
open Lib

let () =
  let handle = Ioctls.open_handle () in
  match Ioctls.pool_configs handle 0L with
  | Ok None -> ()
  | Ok (Some (new_gen, packed)) ->
      Printf.printf "gen: %Lu\n" new_gen;
      let pools = Nvlist.unpack packed in
      let rec iter_pools pair =
        match Nvlist.next_nvpair pools pair with
        | None -> ()
        | Some p ->
            let name = Nvpair.name p in
            Printf.printf "pool name: %s\n" name;
            iter_pools @@ Some p
      in
      iter_pools None
  | Error e -> Printf.printf "error: %s\n" @@ Unix.error_message e

(* Encrypted root filesystems are rejected until they are supported. *)
let () =
  let handle = Ioctls.open_handle () in
  let config = Nvlist.alloc () in
  let fsprops = Nvlist.alloc () in
  Nvlist.add_string fsprops "encryption" "on";
  match Zpool.create handle "testpool" config None (Some fsprops) with
  | Error (_, _, why) -> assert (why = "encryption is TODO")
  | Ok () -> assert false
