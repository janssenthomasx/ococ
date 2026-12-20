(* Differential oracle for the mime crate: runs the original
   lib/mime.ml over the same vectors as mime_harness.sla. *)

let unhex h =
  let n = String.length h / 2 in
  String.init n (fun i -> Char.chr (int_of_string ("0x" ^ String.sub h (2 * i) 2)))

let hex_of s =
  let buf = Buffer.create (String.length s * 2) in
  String.iter (fun c -> Buffer.add_string buf (Printf.sprintf "%02x" (Char.code c))) s;
  Buffer.contents buf

let opt = function Some v -> v | None -> "none"
let b = function true -> "true" | false -> "false"

let dmt name hex = Printf.printf "%s %s\n" name (opt (Mime.detect_media_type (unhex hex)))
let dm name hex = Printf.printf "%s %s\n" name (opt (Mime.detect_media (unhex hex)))
let dt name hex = Printf.printf "%s %s\n" name (Mime.detect (unhex hex))
let it name hex = Printf.printf "%s %s\n" name (b (Mime.is_text (unhex hex)))
let emt name path = Printf.printf "%s %s\n" name (opt (Mime.extension_media_type path))
let fmt name hex path = Printf.printf "%s %s\n" name (opt (Mime.file_media_type (unhex hex) path))
let ess name m = Printf.printf "%s [%s]\n" name (Mime.essence m)
let mte name m = Printf.printf "%s %s\n" name (opt (Mime.media_type_extension m))
let vb name v = Printf.printf "%s %s\n" name (b (Mime.valid_base64 v))
let ivb name v = Printf.printf "%s %s\n" name (b (Mime.is_valid_base64 v))
let dec name v = Printf.printf "%s %s\n" name (hex_of (Mime.base64_decode v))
let dm64 name v = Printf.printf "%s %s\n" name (opt (Mime.detect_media_from_base64 v))
let txt name m = Printf.printf "%s %s\n" name (b (Mime.is_textual m))
let av name m = Printf.printf "%s %s\n" name (b (List.mem m Mime.audio_video))

let () =
  (* detect_media_type *)
  dmt "dmt_png" "89504e470d0a1a0a0000000d49484452";
  dmt "dmt_jpeg" "ffd8ffe000104a46494600";
  dmt "dmt_gif" "47494638396101000100";
  dmt "dmt_riff_webp" "52494646100000005745425056503820";
  dmt "dmt_riff_wave" "524946462400000057415645666d7420";
  dmt "dmt_riff_avi" "5249464610000000415649204c495354";
  dmt "dmt_riff_xxxx" "52494646100000005858585800000000";
  dmt "dmt_riff_short" "52494646100000";
  dmt "dmt_form_aiff" "464f524d0000001041494646";
  dmt "dmt_form_aifc" "464f524d0000001041494643";
  dmt "dmt_form_xxxx" "464f524d0000001058585858";
  dmt "dmt_pdf" "255044462d312e37";
  dmt "dmt_pdf_nodash" "255044467878";
  dmt "dmt_ftyp_avif" "00000018667479706176696600000000";
  dmt "dmt_ftyp_avis" "00000018667479706176697300000000";
  dmt "dmt_ftyp_mif1_avif" "00000020667479706d6966310000000061766966";
  dmt "dmt_ftyp_mif1_plain" "00000020667479706d696631000000006d696631";
  dmt "dmt_ftyp_msf1_avis" "00000020667479706d7366310000000061766973";
  dmt "dmt_ftyp_heic" "00000018667479706865696300000000";
  dmt "dmt_ftyp_hevx" "00000018667479706865767800000000";
  dmt "dmt_ftyp_qt" "00000014717420200000000000000000";
  dmt "dmt_ftyp_m4a" "00000018667479704d34412000000000";
  dmt "dmt_ftyp_isom" "000000186674797069736f6d00000000";
  dmt "dmt_ftyp_tinybox" "0000000c6674797061766966";
  dmt "dmt_ftyp_bigbox" "ffffffff667479706d69663100000000";
  dmt "dmt_ebml_matroska" "1a45dfa3428681014282886d6174726f736b61";
  dmt "dmt_ebml_webm" "1a45dfa3428681014282847765626d";
  dmt "dmt_id3_v3" "49443303000000000000";
  dmt "dmt_id3_v2" "49443302000000000000";
  dmt "dmt_id3_v4" "49443304000000000000";
  dmt "dmt_id3_v5" "49443305000000000000";
  dmt "dmt_id3_v1" "49443301000000000000";
  dmt "dmt_aac" "fff1508000000000";
  dmt "dmt_aac_layer" "fff7508000000000";
  dmt "dmt_mp3_frame" "fffb900000000000";
  dmt "dmt_mp3_layer2" "fffa900000000000";
  dmt "dmt_mp3_layer1" "fff6900000000000";
  dmt "dmt_mp3_badver" "ffe2900000000000";
  dmt "dmt_mp3_badbr" "fffbf00000000000";
  dmt "dmt_mp3_badsr" "fffb9c0000000000";
  dmt "dmt_ogg_theora" "4f676753000000000000000000000000000000000000000000000000807468656f7261";
  dmt "dmt_ogg_plain" "4f67675300000000000000000000000000000000000000000000000001766f7262";
  dmt "dmt_flac" "664c614300000022";
  dmt "dmt_empty" "";
  dmt "dmt_one" "89";
  dmt "dmt_text" "68656c6c6f20776f726c64";
  (* extension_media_type *)
  emt "emt_png" "a.PNG";
  emt "emt_tar_gz" "a.tar.gz";
  emt "emt_noext" "noext";
  emt "emt_hidden" ".hidden";
  emt "emt_dotend" "a.";
  emt "emt_mp3" "dir/file.Mp3";
  emt "emt_empty" "";
  emt "emt_md" "README.md";
  emt "emt_csv" "x.csv";
  emt "emt_heif" "x.heif";
  (* file_media_type *)
  fmt "fmt_png_txt" "89504e470d0a1a0a" "x.txt";
  fmt "fmt_text_md" "68656c6c6f" "x.md";
  fmt "fmt_text_zzz" "68656c6c6f" "x.zzz";
  fmt "fmt_riff_wave_png" "524946462400000057415645666d7420" "x.png";
  (* essence *)
  ess "ess_pdf" "Application/PDF; name=a.pdf";
  ess "ess_trim" " text/plain ";
  ess "ess_html" "TEXT/HTML;charset=utf-8";
  ess "ess_empty" "";
  ess "ess_spaces" "  ";
  ess "ess_semi_space" "a/b ; x";
  ess "ess_tabs" "\ttext/css\n";
  (* media_type_extension *)
  mte "mte_mp3_alias" "audio/mp3";
  mte "mte_xwav" "audio/x-wav";
  mte "mte_jpeg" "image/jpeg";
  mte "mte_aiff" "audio/aiff";
  mte "mte_plain" "text/plain";
  mte "mte_octet" "application/octet-stream";
  mte "mte_png_param" "Image/PNG; q=1";
  mte "mte_webm_alias" "audio/webm";
  mte "mte_flac_alias" "audio/x-flac";
  mte "mte_heif" "image/heif";
  (* is_text *)
  it "it_empty" "";
  it "it_hello" "68656c6c6f";
  it "it_nul" "610062";
  it "it_utf8" "68c3a96c6c6f";
  it "it_trunc_ok" "61c3";
  it "it_trunc_bad" "61c328";
  it "it_overlong" "c080";
  it "it_surrogate" "eda080";
  it "it_toobig" "f4908080";
  it "it_4byte" "f09f9880";
  it "it_3byte_trunc" "e282";
  it "it_3byte_trunc_bad" "e28241";
  it "it_ctrl30" "01020361626364656667";
  it "it_ctrl40" "01020304616263646566";
  it "it_del" "7f616263";
  it "it_ws" "090a0d616263";
  it "it_high_only" "808080";
  (* detect_media *)
  dm "dm_gif87" "47494638376101000100";
  dm "dm_gif89" "47494638396101000100";
  dm "dm_gif38" "47494638386101000100";
  dm "dm_bmp_ok" "424d360000000000000036000000280000000100000001000000";
  dm "dm_bmp_baddib" "424d3600000000000000360000002b0000000100000001000000";
  dm "dm_bmp_badpix" "424d36000000000000000a000000280000000100000001000000";
  dm "dm_bmp_os2" "424d1a000000000000001a0000000c00000001000100";
  dm "dm_pdf_dash" "255044462d312e37";
  dm "dm_pdf_nodash" "2550444678787878";
  dm "dm_webp" "52494646100000005745425056503820";
  dm "dm_riff_wave" "524946462400000057415645666d7420";
  dm "dm_ftyp_avif" "00000018667479706176696600000000";
  dm "dm_ftyp_isom" "000000186674797069736f6d00000000";
  dm "dm_pdf_prefixed" "6a756e6b20746578740a255044462d312e370a25e2e3cfd30a00010203";
  dm "dm_pdf_prefix_binary" "000102255044462d312e370a25e2e3cfd30a00010203";
  dm "dm_pdf_nohigh" "6a756e6b0a255044462d312e370a25252525250a00010203";
  dm "dm_pdf_text_all" "6a756e6b0a255044462d312e370a25e2e3cfd30a";
  dm "dm_text" "68656c6c6f20776f726c64";
  (* detect *)
  dt "dt_text" "68656c6c6f20776f726c64";
  dt "dt_binary" "00010203";
  dt "dt_png" "89504e470d0a1a0a";
  dt "dt_gif38" "47494638386101000100";
  (* base64 *)
  vb "vb_qqeq" "QQ==";
  vb "vb_qq" "QQ";
  vb "vb_qqqeq" "QQQ=";
  vb "vb_qqqq" "QQQQ";
  vb "vb_q" "Q";
  vb "vb_qqeqeqeq" "QQ===";
  vb "vb_qeqeqeq" "Q===";
  vb "vb_qqeqq" "QQ=Q";
  vb "vb_qujd" "QUJD";
  vb "vb_eqeqeqeq" "====";
  vb "vb_qujdraeq" "QUJDRA==";
  vb "vb_qujdra" "QUJDRA";
  vb "vb_qujdraeq1" "QUJDRA=";
  vb "vb_empty" "";
  vb "vb_badchar" "QUJ*";
  ivb "ivb_space" "QU JD";
  ivb "ivb_newline" "QU\nJD";
  ivb "ivb_tab" "Q\tUJD";
  ivb "ivb_empty" "";
  ivb "ivb_only_space" "   ";
  ivb "ivb_clean" "QUJD";
  ivb "ivb_bad" "QU J*";
  dec "dec_qujd" "QUJD";
  dec "dec_qqeq" "QQ==";
  dec "dec_qaeq" "QUE=";
  dec "dec_qujdraeq" "QUJDRA==";
  dec "dec_empty" "";
  dec "dec_partial" "QUJDRA";
  dm64 "dm64_png" "iVBORw0KGgo=";
  dm64 "dm64_text" "aGVsbG8=";
  dm64 "dm64_png_space" "iVBO Rw0K Ggo=";
  dm64 "dm64_short4" "QQ==";
  dm64 "dm64_short2" "QQ";
  dm64 "dm64_jpeg" "/9j/4AAQSkZJRg==";
  dm64 "dm64_gif" "R0lGODlhAQABAAAAAA==";
  (* is_textual / audio_video *)
  txt "txt_empty" "";
  txt "txt_html" "text/html";
  txt "txt_json" "application/json";
  txt "txt_vndjson" "application/vnd.api+json";
  txt "txt_xml" "application/xml";
  txt "txt_svg" "image/svg+xml";
  txt "txt_js" "application/javascript";
  txt "txt_xjs" "application/x-javascript";
  txt "txt_png" "image/png";
  txt "txt_text" "text";
  txt "txt_plusjson" "+json";
  txt "txt_jsonword" "json";
  av "av_wav" "audio/wav";
  av "av_3gpp" "video/3gpp";
  av "av_mp3" "audio/mp3";
  av "av_png" "image/png";
  av "av_wmv" "video/x-ms-wmv"
