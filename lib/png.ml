let write_int32_be buf offset v =
  let v32 = Int32.of_int v in
  Bytes.set buf offset
    (char_of_int (Int32.to_int (Int32.shift_right_logical v32 24) land 0xFF));
  Bytes.set buf (offset + 1)
    (char_of_int (Int32.to_int (Int32.shift_right_logical v32 16) land 0xFF));
  Bytes.set buf (offset + 2)
    (char_of_int (Int32.to_int (Int32.shift_right_logical v32 8) land 0xFF));
  Bytes.set buf (offset + 3) (char_of_int (Int32.to_int v32 land 0xFF))

let crc32 data =
  let table = Array.make 256 0l in
  for n = 0 to 255 do
    let c = ref (Int32.of_int n) in
    for _ = 0 to 7 do
      if Int32.logand !c 1l <> 0l then
        c := Int32.logxor 0xEDB88320l (Int32.shift_right_logical !c 1)
      else c := Int32.shift_right_logical !c 1
    done;
    table.(n) <- !c
  done;

  let crc = ref 0xFFFFFFFFl in
  Bytes.iter
    (fun b ->
      let idx =
        Int32.to_int
          (Int32.logand
             (Int32.logxor !crc (Int32.of_int (int_of_char b)))
             0xFFl)
      in
      crc := Int32.logxor table.(idx) (Int32.shift_right_logical !crc 8))
    data;
  Int32.logxor !crc 0xFFFFFFFFl

let write_chunk oc typ data =
  let len = Bytes.length data in
  let chunk = Bytes.create (4 + 4 + len) in
  write_int32_be chunk 0 len;
  Bytes.blit_string typ 0 chunk 4 4;
  Bytes.blit data 0 chunk 8 len;
  output_bytes oc (Bytes.sub chunk 0 4);
  output_bytes oc (Bytes.sub chunk 4 (4 + len));
  let crc = crc32 (Bytes.sub chunk 4 (4 + len)) in
  let crc_bytes = Bytes.create 4 in
  Bytes.set crc_bytes 0
    (char_of_int (Int32.to_int (Int32.shift_right_logical crc 24) land 0xFF));
  Bytes.set crc_bytes 1
    (char_of_int (Int32.to_int (Int32.shift_right_logical crc 16) land 0xFF));
  Bytes.set crc_bytes 2
    (char_of_int (Int32.to_int (Int32.shift_right_logical crc 8) land 0xFF));
  Bytes.set crc_bytes 3 (char_of_int (Int32.to_int crc land 0xFF));
  output_bytes oc crc_bytes

let save filename bitmap =
  let oc = open_out_bin filename in
  output_string oc "\137PNG\r\n\026\n";

  let ihdr = Bytes.create 13 in
  write_int32_be ihdr 0 bitmap.Bitmap.width;
  write_int32_be ihdr 4 bitmap.Bitmap.height;
  Bytes.set ihdr 8 '\008';
  Bytes.set ihdr 9 '\002';
  Bytes.set ihdr 10 '\000';
  Bytes.set ihdr 11 '\000';
  Bytes.set ihdr 12 '\000';
  write_chunk oc "IHDR" ihdr;

  let row_size = bitmap.Bitmap.width * 3 in
  let data = Buffer.create ((row_size + 1) * bitmap.Bitmap.height) in
  for y = 0 to bitmap.Bitmap.height - 1 do
    Buffer.add_char data '\000';
    for x = 0 to bitmap.Bitmap.width - 1 do
      let idx = ((y * bitmap.Bitmap.width) + x) * 3 in
      Buffer.add_char data (Bytes.get bitmap.Bitmap.data idx);
      Buffer.add_char data (Bytes.get bitmap.Bitmap.data (idx + 1));
      Buffer.add_char data (Bytes.get bitmap.Bitmap.data (idx + 2))
    done
  done;

  let uncompressed = Buffer.to_bytes data in
  let compressed =
    let deflate_stream = Buffer.create (Bytes.length uncompressed + 100) in
    Buffer.add_string deflate_stream "\x78\x01";

    let block_size = 65535 in
    let total_blocks =
      (Bytes.length uncompressed + block_size - 1) / block_size
    in

    for i = 0 to total_blocks - 1 do
      let start_pos = i * block_size in
      let remaining = Bytes.length uncompressed - start_pos in
      let current_size = min block_size remaining in
      let is_final = i = total_blocks - 1 in

      Buffer.add_char deflate_stream (if is_final then '\x01' else '\x00');

      let len_low = current_size land 0xFF in
      let len_high = (current_size lsr 8) land 0xFF in
      Buffer.add_char deflate_stream (char_of_int len_low);
      Buffer.add_char deflate_stream (char_of_int len_high);
      Buffer.add_char deflate_stream (char_of_int (0xFF lxor len_low));
      Buffer.add_char deflate_stream (char_of_int (0xFF lxor len_high));

      Buffer.add_subbytes deflate_stream uncompressed start_pos current_size
    done;

    let adler32 data =
      let a = ref 1 in
      let b = ref 0 in
      Bytes.iter
        (fun c ->
          a := (!a + int_of_char c) mod 65521;
          b := (!b + !a) mod 65521)
        data;
      Int32.logor (Int32.shift_left (Int32.of_int !b) 16) (Int32.of_int !a)
    in
    let checksum = adler32 uncompressed in
    Buffer.add_char deflate_stream
      (char_of_int
         (Int32.to_int (Int32.shift_right_logical checksum 24) land 0xFF));
    Buffer.add_char deflate_stream
      (char_of_int
         (Int32.to_int (Int32.shift_right_logical checksum 16) land 0xFF));
    Buffer.add_char deflate_stream
      (char_of_int
         (Int32.to_int (Int32.shift_right_logical checksum 8) land 0xFF));
    Buffer.add_char deflate_stream
      (char_of_int (Int32.to_int checksum land 0xFF));

    Buffer.to_bytes deflate_stream
  in

  write_chunk oc "IDAT" compressed;
  write_chunk oc "IEND" Bytes.empty;

  close_out oc
