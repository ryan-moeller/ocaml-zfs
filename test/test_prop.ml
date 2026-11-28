open Lib
open Nvpair

let validate_dataset ?(create = false) ?(keyok = false) dataset_type name value
    =
  let nvl = Nvlist.alloc () in
  Nvlist.add_string nvl name value;
  Zfs_prop.validate nvl dataset_type false create keyok

let error_of = function Ok _ -> None | Error (e, _) -> Some e

(* Native properties which may be changed at any time. *)
let () =
  List.iter
    (fun (name, value) ->
      assert (Result.is_ok (validate_dataset Zfs_prop.Filesystem name value)))
    [
      ("quota", "1G");
      ("recordsize", "16K");
      ("compression", "lz4");
      ("readonly", "on");
    ]

(* Readonly properties may never be set. *)
let () =
  List.iter
    (fun create ->
      assert (
        error_of (validate_dataset ~create Zfs_prop.Filesystem "used" "0")
        = Some Error.EzfsPropReadonly))
    [ false; true ]

(* Set-once properties may only be set at creation time. *)
let () =
  let set ?create () =
    validate_dataset ?create Zfs_prop.Volume "volblocksize" "16K"
  in
  assert (Result.is_ok (set ~create:true ()));
  assert (error_of (set ()) = Some Error.EzfsBadProp)

(* Key parameters may also be changed along with the key. *)
let () =
  let set ?create ?keyok () =
    validate_dataset ?create ?keyok Zfs_prop.Filesystem "keyformat" "passphrase"
  in
  assert (Result.is_ok (set ~create:true ~keyok:true ()));
  assert (Result.is_ok (set ~keyok:true ()));
  assert (error_of (set ()) = Some Error.EzfsBadProp)
