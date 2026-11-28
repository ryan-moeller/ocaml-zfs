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

let () =
  List.iter
    (fun (len, flags) ->
      let array = Array.init len Int64.of_int in
      let stat = Util.pool_scan_stat_of_array array in
      assert (stat.pass_error_scrub_pause = 21L);
      assert (stat.pass_scrub_flags = flags))
    [ (22, None); (23, Some 22L) ]
