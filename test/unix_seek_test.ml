let () =
  let f = "unix_seek_test.dat" in
  Out_channel.with_open_bin f (fun oc -> output_string oc (String.make 64 '.'));
  let fd = Unix.openfile f [ Unix.O_RDWR ] 0 in
  let ok = ref true in
  ignore (Unix.LargeFile.lseek fd 24L Unix.SEEK_SET : int64);
  (try ignore (Unix.write_substring fd "ABCD" 0 4 : int)
   with Unix.Unix_error (e, fn, _) ->
     ok := false;
     Printf.printf "write: %s %s\n" fn (Unix.error_message e));
  ignore (Unix.LargeFile.lseek fd 24L Unix.SEEK_SET : int64);
  let b = Bytes.create 4 in
  let n = Unix.read fd b 0 4 in
  let s = Bytes.sub_string b 0 n in
  Printf.printf "read %d: %S\n" n s;
  Unix.close fd;
  let file = In_channel.with_open_bin f In_channel.input_all in
  Printf.printf "file: %S\n" file;
  if s <> "ABCD" || String.sub file 24 4 <> "ABCD" then ok := false;
  Sys.remove f;
  if not !ok then exit 1
