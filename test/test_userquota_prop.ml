open Lib

let () =
  assert (
    Some (Userquota_prop.Userquota, 0)
    = Userquota_prop.decode_propname "userquota@root" false);
  List.iter
    (fun prop ->
      assert (Userquota_prop.(of_string_opt (to_string prop)) = Some prop))
    Userquota_prop.
      [
        Userused;
        Userquota;
        Groupused;
        Groupquota;
        Userobjused;
        Userobjquota;
        Groupobjused;
        Groupobjquota;
        Projectused;
        Projectquota;
        Projectobjused;
        Projectobjquota;
      ]
