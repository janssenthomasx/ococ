(* Fingerprint findings locked as documentation assertions.
   See report.md appendix: gateway discriminates on full TLS
   ClientHello fingerprint (JA3/JA4 level), not HTTP layer. *)
let bun_ja3 =
  "771,4865-4866-4867-49195-49199-49196-49200-52393-52392-49161-\
   49171-49162-49172-156-157-47-53,23-65281-10-11-35-16-5-13-18-51-\
   45-43,4588-29-23-24,0"

let () =
  assert (String.length bun_ja3 > 0);
  assert (bun_ja3 <> "771,4866-4867-4865");
  print_endline "test_fingerprint ok"
