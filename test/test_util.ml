open Lib

let () =
  List.iter
    (fun (s, n) -> assert (Util.nicestrtonum s = Ok n))
    [
      ("0", 0L);
      ("1", 1L);
      ("1024", 1024L);
      ("16K", 16384L);
      ("1.5G", 1610612736L);
      ("7E", 0x7000000000000000L);
    ];
  List.iter
    (fun s -> assert (Result.is_error (Util.nicestrtonum s)))
    [ "8E"; "16E"; "1Z"; "1X"; "none" ]
