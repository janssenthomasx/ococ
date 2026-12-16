open Ocaml_opencode_lib

(* Ported unit tests, next core batch: pdf.test.ts,
   wellknown.test.ts, shared-cache.test.ts, usage-limits.test.ts,
   reference.test.ts. Effect-harness wiring (layers, fibers,
   TestClock) is expressed with injected HTTP/KV/clock/scheduler
   and real threads joining loads; the decisions those tests
   assert are ported case for case. *)

let expect_ok = function Ok value -> value | Error _ -> assert false

(* ---------- pdf.test.ts ---------- *)

(* Generated with pypdf: -owner files have only an owner password
   (permissions-only), -user files need "secret" to open. RC4-40
   is revision 2, RC4-128 revision 3, AES-128 revision 4 and
   AES-256 revisions 5 and 6. Fixtures embedded base64. *)
let pdf_fixtures =
  [
    ("plain",
      "JVBERi0xLjQKMSAwIG9iago8PC9UeXBlL0NhdGFsb2cvUGFnZXMgMiAwIFI+PgplbmRvYmoKMiAw" ^
      "IG9iago8PC9UeXBlL1BhZ2VzL0tpZHNbMyAwIFJdL0NvdW50IDE+PgplbmRvYmoKMyAwIG9iago8" ^
      "PC9UeXBlL1BhZ2UvUGFyZW50IDIgMCBSL01lZGlhQm94WzAgMCA2MTIgNzkyXS9Db250ZW50cyA0" ^
      "IDAgUi9SZXNvdXJjZXM8PC9Gb250PDwvRjEgNSAwIFI+Pj4+Pj4KZW5kb2JqCjQgMCBvYmoKPDwv" ^
      "TGVuZ3RoIDU5Pj5zdHJlYW0KQlQgL0YxIDI0IFRmIDcyIDcwMCBUZCAoVGhlIHNlY3JldCB3b3Jk" ^
      "IGlzIFBJTkVBUFBMRSkgVGogRVQKZW5kc3RyZWFtCmVuZG9iago1IDAgb2JqCjw8L1R5cGUvRm9u" ^
      "dC9TdWJ0eXBlL1R5cGUxL0Jhc2VGb250L0hlbHZldGljYT4+CmVuZG9iagp4cmVmCjAgNgowMDAw" ^
      "MDAwMDAwIDY1NTM1IGYgCjAwMDAwMDAwMDkgMDAwMDAgbiAKMDAwMDAwMDA1NCAwMDAwMCBuIAow" ^
      "MDAwMDAwMTA1IDAwMDAwIG4gCjAwMDAwMDAyMTcgMDAwMDAgbiAKMDAwMDAwMDMyMyAwMDAwMCBu" ^
      "IAp0cmFpbGVyPDwvU2l6ZSA2L1Jvb3QgMSAwIFI+PgpzdGFydHhyZWYKMzg2CiUlRU9GCg==");
    ("owner-rc40",
      "JVBERi0xLjMKJeLjz9MKMSAwIG9iago8PAovVHlwZSAvQ2F0YWxvZwovUGFnZXMgMiAwIFIKPj4K" ^
      "ZW5kb2JqCjIgMCBvYmoKPDwKL1R5cGUgL1BhZ2VzCi9LaWRzIFsgMyAwIFIgXQovQ291bnQgMQo+" ^
      "PgplbmRvYmoKMyAwIG9iago8PAovVHlwZSAvUGFnZQovUGFyZW50IDIgMCBSCi9NZWRpYUJveCBb" ^
      "IDAgMCA2MTIgNzkyIF0KL0NvbnRlbnRzIDQgMCBSCi9SZXNvdXJjZXMgPDwKL0ZvbnQgPDwKL0Yx" ^
      "IDUgMCBSCj4+Cj4+Cj4+CmVuZG9iago0IDAgb2JqCjw8Ci9MZW5ndGggNTkKPj4Kc3RyZWFtCpjR" ^
      "owBYSDYuOVhjvBdzOLSFPnhZRhmlkbtHd+WBmvXuV8I7TqoubjrRoZsqHWcUcjJYYruyjpnccssO" ^
      "CmVuZHN0cmVhbQplbmRvYmoKNSAwIG9iago8PAovVHlwZSAvRm9udAovU3VidHlwZSAvVHlwZTEK" ^
      "L0Jhc2VGb250IC9IZWx2ZXRpY2EKPj4KZW5kb2JqCjYgMCBvYmoKPDwKL1YgMQovUiAyCi9MZW5n" ^
      "dGggNDAKL1AgNDI5NDk2NzI5MgovRmlsdGVyIC9TdGFuZGFyZAovTyA8YTBiMTMwZWQ2OWZlNTU5" ^
      "MDJkYzMzZDhjNjAyMzc5Yzg1NmZlN2VkMTVlOWQ4ZTBiYWNkNzM2N2E1ZjY3YjZkYz4KL1UgPGM5" ^
      "YTA5MDE2MmFmZGI1NTcxNTYzY2NlZTI5NDFjNWI1ZjBjYjQ4Y2U0NjNhYWQzOGI3NjY3NTYyZjJj" ^
      "MGFiNjk+Cj4+CmVuZG9iagp4cmVmCjAgNwowMDAwMDAwMDAwIDY1NTM1IGYgCjAwMDAwMDAwMTUg" ^
      "MDAwMDAgbiAKMDAwMDAwMDA2NCAwMDAwMCBuIAowMDAwMDAwMTIzIDAwMDAwIG4gCjAwMDAwMDAy" ^
      "NTEgMDAwMDAgbiAKMDAwMDAwMDM2MCAwMDAwMCBuIAowMDAwMDAwNDMwIDAwMDAwIG4gCnRyYWls" ^
      "ZXIKPDwKL1NpemUgNwovUm9vdCAxIDAgUgovSUQgWyA8OGE1ODEwMWY0YWJkZmJmNmVlYjgyY2Ix" ^
      "YjkwMGY2Y2E+IDw4YTU4MTAxZjRhYmRmYmY2ZWViODJjYjFiOTAwZjZjYT4gXQovRW5jcnlwdCA2" ^
      "IDAgUgo+PgpzdGFydHhyZWYKNjQ0CiUlRU9GCg==");
    ("owner-rc4",
      "JVBERi0xLjMKJeLjz9MKMSAwIG9iago8PAovVHlwZSAvQ2F0YWxvZwovUGFnZXMgMiAwIFIKPj4K" ^
      "ZW5kb2JqCjIgMCBvYmoKPDwKL1R5cGUgL1BhZ2VzCi9LaWRzIFsgMyAwIFIgXQovQ291bnQgMQo+" ^
      "PgplbmRvYmoKMyAwIG9iago8PAovVHlwZSAvUGFnZQovUGFyZW50IDIgMCBSCi9NZWRpYUJveCBb" ^
      "IDAgMCA2MTIgNzkyIF0KL0NvbnRlbnRzIDQgMCBSCi9SZXNvdXJjZXMgPDwKL0ZvbnQgPDwKL0Yx" ^
      "IDUgMCBSCj4+Cj4+Cj4+CmVuZG9iago0IDAgb2JqCjw8Ci9MZW5ndGggNTkKPj4Kc3RyZWFtCmUk" ^
      "iFbSZQGz3HmRN1pvDSvAZBDngK+PpvlgoYxRpq0YodjZyLIez6qyBvMGw/Ur2DDFp7d6I5TLnA/o" ^
      "CmVuZHN0cmVhbQplbmRvYmoKNSAwIG9iago8PAovVHlwZSAvRm9udAovU3VidHlwZSAvVHlwZTEK" ^
      "L0Jhc2VGb250IC9IZWx2ZXRpY2EKPj4KZW5kb2JqCjYgMCBvYmoKPDwKL1YgMgovUiAzCi9MZW5n" ^
      "dGggMTI4Ci9QIDQyOTQ5NjcyOTIKL0ZpbHRlciAvU3RhbmRhcmQKL08gPDVhMGMwYjU1ZGVkYTcy" ^
      "M2Q2YTFhNzdjYTAyMGUwYmY5MTI3M2QwMjczM2M0NzQ4YzcwMGQ5ZWI5YTZkNjhhMDk+Ci9VIDwx" ^
      "Mjk5OWQwZjQyNjIzNTQzNzM3OTM2ODRlZGEyYjZmOTI4YmY0ZTVlNGU3NThhNDE2NDAwNGU1NmZm" ^
      "ZmEwMTA4Pgo+PgplbmRvYmoKeHJlZgowIDcKMDAwMDAwMDAwMCA2NTUzNSBmIAowMDAwMDAwMDE1" ^
      "IDAwMDAwIG4gCjAwMDAwMDAwNjQgMDAwMDAgbiAKMDAwMDAwMDEyMyAwMDAwMCBuIAowMDAwMDAw" ^
      "MjUxIDAwMDAwIG4gCjAwMDAwMDAzNjAgMDAwMDAgbiAKMDAwMDAwMDQzMCAwMDAwMCBuIAp0cmFp" ^
      "bGVyCjw8Ci9TaXplIDcKL1Jvb3QgMSAwIFIKL0lEIFsgPDRjZGI3OGEwNmY4MzRkMDAyZDM1ZWEw" ^
      "ZjQyNTQyODU1PiA8NGNkYjc4YTA2ZjgzNGQwMDJkMzVlYTBmNDI1NDI4NTU+IF0KL0VuY3J5cHQg" ^
      "NiAwIFIKPj4Kc3RhcnR4cmVmCjY0NQolJUVPRgo=");
    ("owner-aes128",
      "JVBERi0xLjMKJeLjz9MKMSAwIG9iago8PAovVHlwZSAvQ2F0YWxvZwovUGFnZXMgMiAwIFIKPj4K" ^
      "ZW5kb2JqCjIgMCBvYmoKPDwKL1R5cGUgL1BhZ2VzCi9LaWRzIFsgMyAwIFIgXQovQ291bnQgMQo+" ^
      "PgplbmRvYmoKMyAwIG9iago8PAovVHlwZSAvUGFnZQovUGFyZW50IDIgMCBSCi9NZWRpYUJveCBb" ^
      "IDAgMCA2MTIgNzkyIF0KL0NvbnRlbnRzIDQgMCBSCi9SZXNvdXJjZXMgPDwKL0ZvbnQgPDwKL0Yx" ^
      "IDUgMCBSCj4+Cj4+Cj4+CmVuZG9iago0IDAgb2JqCjw8Ci9MZW5ndGggODAKPj4Kc3RyZWFtCh0Q" ^
      "FwWAVeBzIAIbQ/D4DlPQNjtFrOOdT0wdTqc84UcR85StpwOx66wdCSkoDa43niSS2LZtk3siCIsA" ^
      "s6/5BcpSCDZKdmZ2ozEhLkZ8W7SACmVuZHN0cmVhbQplbmRvYmoKNSAwIG9iago8PAovVHlwZSAv" ^
      "Rm9udAovU3VidHlwZSAvVHlwZTEKL0Jhc2VGb250IC9IZWx2ZXRpY2EKPj4KZW5kb2JqCjYgMCBv" ^
      "YmoKPDwKL1YgNAovUiA0Ci9MZW5ndGggMTI4Ci9QIDQyOTQ5NjcyOTIKL0ZpbHRlciAvU3RhbmRh" ^
      "cmQKL08gPDVhMGMwYjU1ZGVkYTcyM2Q2YTFhNzdjYTAyMGUwYmY5MTI3M2QwMjczM2M0NzQ4Yzcw" ^
      "MGQ5ZWI5YTZkNjhhMDk+Ci9VIDw2NGQxNDRhZjU0M2FhMDY0NDJhZTllZWI1OTdiZWFhZDI4YmY0" ^
      "ZTVlNGU3NThhNDE2NDAwNGU1NmZmZmEwMTA4PgovQ0YgPDwKL1N0ZENGIDw8Ci9BdXRoRXZlbnQg" ^
      "L0RvY09wZW4KL0NGTSAvQUVTVjIKL0xlbmd0aCAxNgo+Pgo+PgovU3RtRiAvU3RkQ0YKL1N0ckYg" ^
      "L1N0ZENGCj4+CmVuZG9iagp4cmVmCjAgNwowMDAwMDAwMDAwIDY1NTM1IGYgCjAwMDAwMDAwMTUg" ^
      "MDAwMDAgbiAKMDAwMDAwMDA2NCAwMDAwMCBuIAowMDAwMDAwMTIzIDAwMDAwIG4gCjAwMDAwMDAy" ^
      "NTEgMDAwMDAgbiAKMDAwMDAwMDM4MSAwMDAwMCBuIAowMDAwMDAwNDUxIDAwMDAwIG4gCnRyYWls" ^
      "ZXIKPDwKL1NpemUgNwovUm9vdCAxIDAgUgovSUQgWyA8Y2Q4NGQ4M2ExNjE2MmQ4ZmYyMmE1NWFk" ^
      "ZTUxNTA5ZTk+IDxjZDg0ZDgzYTE2MTYyZDhmZjIyYTU1YWRlNTE1MDllOT4gXQovRW5jcnlwdCA2" ^
      "IDAgUgo+PgpzdGFydHhyZWYKNzU4CiUlRU9GCg==");
    ("owner-aes256-r5",
      "JVBERi0xLjMKJeLjz9MKMSAwIG9iago8PAovVHlwZSAvQ2F0YWxvZwovUGFnZXMgMiAwIFIKPj4K" ^
      "ZW5kb2JqCjIgMCBvYmoKPDwKL1R5cGUgL1BhZ2VzCi9LaWRzIFsgMyAwIFIgXQovQ291bnQgMQo+" ^
      "PgplbmRvYmoKMyAwIG9iago8PAovVHlwZSAvUGFnZQovUGFyZW50IDIgMCBSCi9NZWRpYUJveCBb" ^
      "IDAgMCA2MTIgNzkyIF0KL0NvbnRlbnRzIDQgMCBSCi9SZXNvdXJjZXMgPDwKL0ZvbnQgPDwKL0Yx" ^
      "IDUgMCBSCj4+Cj4+Cj4+CmVuZG9iago0IDAgb2JqCjw8Ci9MZW5ndGggODAKPj4Kc3RyZWFtCtQL" ^
      "MpxOq3AuOfgNTTqmSO2xtANGcNT0uS/tO9UEAVCLyq2ufWZnR5wreZZvyYZWZ0FKfKUzIMkdONr+" ^
      "XAAi6g1tdPozVckhvOu+JEpTUHo+CmVuZHN0cmVhbQplbmRvYmoKNSAwIG9iago8PAovVHlwZSAv" ^
      "Rm9udAovU3VidHlwZSAvVHlwZTEKL0Jhc2VGb250IC9IZWx2ZXRpY2EKPj4KZW5kb2JqCjYgMCBv" ^
      "YmoKPDwKL1YgNQovUiA1Ci9MZW5ndGggMjU2Ci9QIDQyOTQ5NjcyOTIKL0ZpbHRlciAvU3RhbmRh" ^
      "cmQKL08gPDJlMjQ3NGZhNjU4MmQ3ZTU1M2UxMGVjZjFlMTk5ZThlNWViYTc1YzllYzNlN2Y2YWU5" ^
      "MWRmNTAwOWE4ZDFmOGM5OTY2NzFhNTdkOTgzZjg5OGZlOTBlYTYxNGYyYzMyZj4KL1UgPDU4NmNh" ^
      "MjMwN2U4MjJlMWNjMzI2NWM4NmY3N2NlY2EyOTQ2ZjZmNjdhZmQ5OGY0NTU5Y2E4NzQzNzExMDkx" ^
      "NzI3YjQ0OWFkOWNiNmUyYjhkMDBjMjY2YTQxMzhmNmZjOD4KL0NGIDw8Ci9TdGRDRiA8PAovQXV0" ^
      "aEV2ZW50IC9Eb2NPcGVuCi9DRk0gL0FFU1YzCi9MZW5ndGggMzIKPj4KPj4KL1N0bUYgL1N0ZENG" ^
      "Ci9TdHJGIC9TdGRDRgovT0UgPGQ1NzUyY2FhOTQ1NWM3MzVkNGM4Y2VhMTcyYTIyMjU1NDA4NDIw" ^
      "ZjFjZmFlOWViYTBiOTA3YTg2NTFlNDY0ZjY+Ci9VRSA8MzcwNjRlZjNkZjVjN2Q3ZWU2N2ZjNWU3" ^
      "MGI3ZmRkYjQzMjJmMTgyNmJkMjQxYTMyN2VjOTg2YzZhYzhmMjk3MT4KL1Blcm1zIDxkZTRkNDgy" ^
      "ZDA1ZjljZDVkNDUzMDI3ZTM4NWUxYjMzOD4KPj4KZW5kb2JqCnhyZWYKMCA3CjAwMDAwMDAwMDAg" ^
      "NjU1MzUgZiAKMDAwMDAwMDAxNSAwMDAwMCBuIAowMDAwMDAwMDY0IDAwMDAwIG4gCjAwMDAwMDAx" ^
      "MjMgMDAwMDAgbiAKMDAwMDAwMDI1MSAwMDAwMCBuIAowMDAwMDAwMzgxIDAwMDAwIG4gCjAwMDAw" ^
      "MDA0NTEgMDAwMDAgbiAKdHJhaWxlcgo8PAovU2l6ZSA3Ci9Sb290IDEgMCBSCi9JRCBbIDw0Nzg3" ^
      "ODhhODhjZWMyYWNlODY0NTFkNWY1Y2YwMWE5ND4gPDQ3ODc4OGE4OGNlYzJhY2U4NjQ1MWQ1ZjVj" ^
      "ZjAxYTk0PiBdCi9FbmNyeXB0IDYgMCBSCj4+CnN0YXJ0eHJlZgoxMDA2CiUlRU9GCg==");
    ("owner-aes256",
      "JVBERi0xLjMKJeLjz9MKMSAwIG9iago8PAovVHlwZSAvQ2F0YWxvZwovUGFnZXMgMiAwIFIKPj4K" ^
      "ZW5kb2JqCjIgMCBvYmoKPDwKL1R5cGUgL1BhZ2VzCi9LaWRzIFsgMyAwIFIgXQovQ291bnQgMQo+" ^
      "PgplbmRvYmoKMyAwIG9iago8PAovVHlwZSAvUGFnZQovUGFyZW50IDIgMCBSCi9NZWRpYUJveCBb" ^
      "IDAgMCA2MTIgNzkyIF0KL0NvbnRlbnRzIDQgMCBSCi9SZXNvdXJjZXMgPDwKL0ZvbnQgPDwKL0Yx" ^
      "IDUgMCBSCj4+Cj4+Cj4+CmVuZG9iago0IDAgb2JqCjw8Ci9MZW5ndGggODAKPj4Kc3RyZWFtCmNf" ^
      "/7OQdaCaM5G53ltidCUlTsrA64FeJaJkm9h06BVkieU0gWlvWfr2c9p/WZhWvctqzK9h/kqb2rqI" ^
      "3Fzs+uTyq6QY7TEld82C4chjjJ8TCmVuZHN0cmVhbQplbmRvYmoKNSAwIG9iago8PAovVHlwZSAv" ^
      "Rm9udAovU3VidHlwZSAvVHlwZTEKL0Jhc2VGb250IC9IZWx2ZXRpY2EKPj4KZW5kb2JqCjYgMCBv" ^
      "YmoKPDwKL1YgNQovUiA2Ci9MZW5ndGggMjU2Ci9QIDQyOTQ5NjcyOTIKL0ZpbHRlciAvU3RhbmRh" ^
      "cmQKL08gPDk2NWYyNmFiMzhlZDkxMTE2NjczYmVhNGQyY2NmYzFhYmYyMGFhODg1NTZjMWI2NjBj" ^
      "ODA0YjExNGU2Zjg1Mjk0ZTMxYzVlNDE3YTg4ZGM0ZDZlMjRiZGE1MTUyZWM5Mz4KL1UgPDliY2Ri" ^
      "YjdmYzdjYTM3MWIxNTNlZGMzN2UwNTJhOWI5OTI3YmJiY2ZiMTg1ZmFjMDYxOTFhNGQzMGY3OTAy" ^
      "NDc2YjEwYzY0NTNkYzJlZDQwMzRlNmVmYTQ5MWVlZGM4OT4KL0NGIDw8Ci9TdGRDRiA8PAovQXV0" ^
      "aEV2ZW50IC9Eb2NPcGVuCi9DRk0gL0FFU1YzCi9MZW5ndGggMzIKPj4KPj4KL1N0bUYgL1N0ZENG" ^
      "Ci9TdHJGIC9TdGRDRgovT0UgPGMzZDI5OTgzYjk4MTUwZmFhOTAyMDk4NWU4ZDIxY2I1YzljYjQx" ^
      "MmExZWE4YWZkMjYzM2QyNjU4MzY1NzRlZWU+Ci9VRSA8YzEwNDk2YmY3ZGVmMzAxYjc2MDBjMjIz" ^
      "NWIyNTliZThhZWVjYWRlNjdkZTUwZGM3MjMwYmE4MmI0MGRmOTNiZT4KL1Blcm1zIDwwZDQ3OGQx" ^
      "NTY2YmRhMmY2OThlNjhhN2VlOTg4YjkxNz4KPj4KZW5kb2JqCnhyZWYKMCA3CjAwMDAwMDAwMDAg" ^
      "NjU1MzUgZiAKMDAwMDAwMDAxNSAwMDAwMCBuIAowMDAwMDAwMDY0IDAwMDAwIG4gCjAwMDAwMDAx" ^
      "MjMgMDAwMDAgbiAKMDAwMDAwMDI1MSAwMDAwMCBuIAowMDAwMDAwMzgxIDAwMDAwIG4gCjAwMDAw" ^
      "MDA0NTEgMDAwMDAgbiAKdHJhaWxlcgo8PAovU2l6ZSA3Ci9Sb290IDEgMCBSCi9JRCBbIDxlNGUy" ^
      "ZjVmZmQxMGFmODg0MDc2ZWFlNTk5MWRjODlmZj4gPGU0ZTJmNWZmZDEwYWY4ODQwNzZlYWU1OTkx" ^
      "ZGM4OWZmPiBdCi9FbmNyeXB0IDYgMCBSCj4+CnN0YXJ0eHJlZgoxMDA2CiUlRU9GCg==");
    ("user-rc40",
      "JVBERi0xLjMKJeLjz9MKMSAwIG9iago8PAovVHlwZSAvQ2F0YWxvZwovUGFnZXMgMiAwIFIKPj4K" ^
      "ZW5kb2JqCjIgMCBvYmoKPDwKL1R5cGUgL1BhZ2VzCi9LaWRzIFsgMyAwIFIgXQovQ291bnQgMQo+" ^
      "PgplbmRvYmoKMyAwIG9iago8PAovVHlwZSAvUGFnZQovUGFyZW50IDIgMCBSCi9NZWRpYUJveCBb" ^
      "IDAgMCA2MTIgNzkyIF0KL0NvbnRlbnRzIDQgMCBSCi9SZXNvdXJjZXMgPDwKL0ZvbnQgPDwKL0Yx" ^
      "IDUgMCBSCj4+Cj4+Cj4+CmVuZG9iago0IDAgb2JqCjw8Ci9MZW5ndGggNTkKPj4Kc3RyZWFtCis9" ^
      "6psgyiPQvO0O2zNUuaBC6JlHBtgyOLEZZJ2yn99322cattlFM9CHkeDIBJDbeYxt9sOwqo0oDUEl" ^
      "CmVuZHN0cmVhbQplbmRvYmoKNSAwIG9iago8PAovVHlwZSAvRm9udAovU3VidHlwZSAvVHlwZTEK" ^
      "L0Jhc2VGb250IC9IZWx2ZXRpY2EKPj4KZW5kb2JqCjYgMCBvYmoKPDwKL1YgMQovUiAyCi9MZW5n" ^
      "dGggNDAKL1AgNDI5NDk2NzI5MgovRmlsdGVyIC9TdGFuZGFyZAovTyA8ZmI2YjFkYzE0MmZmZjc2" ^
      "ZTA3OWQzZGFmMTU5ODFjYzAzNjg2ODE5ZDhmZmQ5ZWE1ODM2ZDRmZWMwNWI0ZjBhYT4KL1UgPDkw" ^
      "MDUwM2EyNDU4MjdhNTJmYzc1ZTJhYWZmNmZhOTg3YjI0NGYyMjQ1ODVlZjljZGY2YjEwYTU5NjRl" ^
      "ZWI4ODI+Cj4+CmVuZG9iagp4cmVmCjAgNwowMDAwMDAwMDAwIDY1NTM1IGYgCjAwMDAwMDAwMTUg" ^
      "MDAwMDAgbiAKMDAwMDAwMDA2NCAwMDAwMCBuIAowMDAwMDAwMTIzIDAwMDAwIG4gCjAwMDAwMDAy" ^
      "NTEgMDAwMDAgbiAKMDAwMDAwMDM2MCAwMDAwMCBuIAowMDAwMDAwNDMwIDAwMDAwIG4gCnRyYWls" ^
      "ZXIKPDwKL1NpemUgNwovUm9vdCAxIDAgUgovSUQgWyA8ZGRhYTZhZjYyODIwMjhmOGVhMzQ1MDcz" ^
      "YzExYmY2ZDI+IDxkZGFhNmFmNjI4MjAyOGY4ZWEzNDUwNzNjMTFiZjZkMj4gXQovRW5jcnlwdCA2" ^
      "IDAgUgo+PgpzdGFydHhyZWYKNjQ0CiUlRU9GCg==");
    ("user-rc4",
      "JVBERi0xLjMKJeLjz9MKMSAwIG9iago8PAovVHlwZSAvQ2F0YWxvZwovUGFnZXMgMiAwIFIKPj4K" ^
      "ZW5kb2JqCjIgMCBvYmoKPDwKL1R5cGUgL1BhZ2VzCi9LaWRzIFsgMyAwIFIgXQovQ291bnQgMQo+" ^
      "PgplbmRvYmoKMyAwIG9iago8PAovVHlwZSAvUGFnZQovUGFyZW50IDIgMCBSCi9NZWRpYUJveCBb" ^
      "IDAgMCA2MTIgNzkyIF0KL0NvbnRlbnRzIDQgMCBSCi9SZXNvdXJjZXMgPDwKL0ZvbnQgPDwKL0Yx" ^
      "IDUgMCBSCj4+Cj4+Cj4+CmVuZG9iago0IDAgb2JqCjw8Ci9MZW5ndGggNTkKPj4Kc3RyZWFtCs+i" ^
      "qV8r+zSYEOMiAkI2gcdw/osTTdkqDAhwJeIps4NF4k1UHaCF7WOfnZ+e8IEXW8lUpdk7Q7rWOHaT" ^
      "CmVuZHN0cmVhbQplbmRvYmoKNSAwIG9iago8PAovVHlwZSAvRm9udAovU3VidHlwZSAvVHlwZTEK" ^
      "L0Jhc2VGb250IC9IZWx2ZXRpY2EKPj4KZW5kb2JqCjYgMCBvYmoKPDwKL1YgMgovUiAzCi9MZW5n" ^
      "dGggMTI4Ci9QIDQyOTQ5NjcyOTIKL0ZpbHRlciAvU3RhbmRhcmQKL08gPDAxZDYyNjc5ZjVkYmQw" ^
      "YzM0MDQ0NzdlOTc3YjU2ZWYxNzIwYjJmNmJlMmE0NjQyMjVmYjdlNzJmZmMwNWNjN2Y+Ci9VIDw2" ^
      "NzRkNzE2MGQyMzYwOGMyMzlkZTg0M2VlZWE0ZWJlZTI4YmY0ZTVlNGU3NThhNDE2NDAwNGU1NmZm" ^
      "ZmEwMTA4Pgo+PgplbmRvYmoKeHJlZgowIDcKMDAwMDAwMDAwMCA2NTUzNSBmIAowMDAwMDAwMDE1" ^
      "IDAwMDAwIG4gCjAwMDAwMDAwNjQgMDAwMDAgbiAKMDAwMDAwMDEyMyAwMDAwMCBuIAowMDAwMDAw" ^
      "MjUxIDAwMDAwIG4gCjAwMDAwMDAzNjAgMDAwMDAgbiAKMDAwMDAwMDQzMCAwMDAwMCBuIAp0cmFp" ^
      "bGVyCjw8Ci9TaXplIDcKL1Jvb3QgMSAwIFIKL0lEIFsgPDlmNDE5ZTc0YWMyOTdlZmNlZjU0Yjcz" ^
      "MGVkMTExZjQwPiA8OWY0MTllNzRhYzI5N2VmY2VmNTRiNzMwZWQxMTFmNDA+IF0KL0VuY3J5cHQg" ^
      "NiAwIFIKPj4Kc3RhcnR4cmVmCjY0NQolJUVPRgo=");
    ("user-aes128",
      "JVBERi0xLjMKJeLjz9MKMSAwIG9iago8PAovVHlwZSAvQ2F0YWxvZwovUGFnZXMgMiAwIFIKPj4K" ^
      "ZW5kb2JqCjIgMCBvYmoKPDwKL1R5cGUgL1BhZ2VzCi9LaWRzIFsgMyAwIFIgXQovQ291bnQgMQo+" ^
      "PgplbmRvYmoKMyAwIG9iago8PAovVHlwZSAvUGFnZQovUGFyZW50IDIgMCBSCi9NZWRpYUJveCBb" ^
      "IDAgMCA2MTIgNzkyIF0KL0NvbnRlbnRzIDQgMCBSCi9SZXNvdXJjZXMgPDwKL0ZvbnQgPDwKL0Yx" ^
      "IDUgMCBSCj4+Cj4+Cj4+CmVuZG9iago0IDAgb2JqCjw8Ci9MZW5ndGggODAKPj4Kc3RyZWFtCokV" ^
      "zDjo48Yk13VgFA8h7oHC+Pyj4P5UYyFLmmY5mZOq6mOrav8pwRpefnUFHz1xe+drKSfNpZHITOIY" ^
      "Mr38YATOt9KOqRbmAkzUwtGb5UqbCmVuZHN0cmVhbQplbmRvYmoKNSAwIG9iago8PAovVHlwZSAv" ^
      "Rm9udAovU3VidHlwZSAvVHlwZTEKL0Jhc2VGb250IC9IZWx2ZXRpY2EKPj4KZW5kb2JqCjYgMCBv" ^
      "YmoKPDwKL1YgNAovUiA0Ci9MZW5ndGggMTI4Ci9QIDQyOTQ5NjcyOTIKL0ZpbHRlciAvU3RhbmRh" ^
      "cmQKL08gPDAxZDYyNjc5ZjVkYmQwYzM0MDQ0NzdlOTc3YjU2ZWYxNzIwYjJmNmJlMmE0NjQyMjVm" ^
      "YjdlNzJmZmMwNWNjN2Y+Ci9VIDw2ZDVlNDAxNDZkZGY5MjU5N2RiOTI5YjNjMGVhZjU2NTI4YmY0" ^
      "ZTVlNGU3NThhNDE2NDAwNGU1NmZmZmEwMTA4PgovQ0YgPDwKL1N0ZENGIDw8Ci9BdXRoRXZlbnQg" ^
      "L0RvY09wZW4KL0NGTSAvQUVTVjIKL0xlbmd0aCAxNgo+Pgo+PgovU3RtRiAvU3RkQ0YKL1N0ckYg" ^
      "L1N0ZENGCj4+CmVuZG9iagp4cmVmCjAgNwowMDAwMDAwMDAwIDY1NTM1IGYgCjAwMDAwMDAwMTUg" ^
      "MDAwMDAgbiAKMDAwMDAwMDA2NCAwMDAwMCBuIAowMDAwMDAwMTIzIDAwMDAwIG4gCjAwMDAwMDAy" ^
      "NTEgMDAwMDAgbiAKMDAwMDAwMDM4MSAwMDAwMCBuIAowMDAwMDAwNDUxIDAwMDAwIG4gCnRyYWls" ^
      "ZXIKPDwKL1NpemUgNwovUm9vdCAxIDAgUgovSUQgWyA8MDkwODYzYmY5ZWU3ODg3ZDM3M2E1NTEx" ^
      "MTM4MGMzYzk+IDwwOTA4NjNiZjllZTc4ODdkMzczYTU1MTExMzgwYzNjOT4gXQovRW5jcnlwdCA2" ^
      "IDAgUgo+PgpzdGFydHhyZWYKNzU4CiUlRU9GCg==");
    ("user-aes256-r5",
      "JVBERi0xLjMKJeLjz9MKMSAwIG9iago8PAovVHlwZSAvQ2F0YWxvZwovUGFnZXMgMiAwIFIKPj4K" ^
      "ZW5kb2JqCjIgMCBvYmoKPDwKL1R5cGUgL1BhZ2VzCi9LaWRzIFsgMyAwIFIgXQovQ291bnQgMQo+" ^
      "PgplbmRvYmoKMyAwIG9iago8PAovVHlwZSAvUGFnZQovUGFyZW50IDIgMCBSCi9NZWRpYUJveCBb" ^
      "IDAgMCA2MTIgNzkyIF0KL0NvbnRlbnRzIDQgMCBSCi9SZXNvdXJjZXMgPDwKL0ZvbnQgPDwKL0Yx" ^
      "IDUgMCBSCj4+Cj4+Cj4+CmVuZG9iago0IDAgb2JqCjw8Ci9MZW5ndGggODAKPj4Kc3RyZWFtCoM5" ^
      "HOQSYaVVypDCouD2wUeIwxfYVDlNP1Grii1Ydc9QfWUNQGXLYkiLuPXlg0pKkg3r3L8yc0TC7g1F" ^
      "3xWV/nsCjg39y5B3aswIn6F0W2lXCmVuZHN0cmVhbQplbmRvYmoKNSAwIG9iago8PAovVHlwZSAv" ^
      "Rm9udAovU3VidHlwZSAvVHlwZTEKL0Jhc2VGb250IC9IZWx2ZXRpY2EKPj4KZW5kb2JqCjYgMCBv" ^
      "YmoKPDwKL1YgNQovUiA1Ci9MZW5ndGggMjU2Ci9QIDQyOTQ5NjcyOTIKL0ZpbHRlciAvU3RhbmRh" ^
      "cmQKL08gPDNhZTBkNjg5ZGMwNWEyOGI3MWI0ODY5ODMwZDI5ODEwY2ZiNzQ3OTQ4NDdiMGQ1ZGQ3" ^
      "NzkwZTkyOTJiOTFlOWUxYTNiMDVlNDRkNjRmNjM4NDY2Y2I2OGZjZGEwMDc3Nz4KL1UgPDJiZWUx" ^
      "MWE0MWRlYTQ5NzgzZGZmYzc4MmQyYmY5N2U2NzhjNWRkMjJhNTU4NTA5NzBmMmJjZTBhNjgyOGQw" ^
      "OTY5ODYwZjc1NjM2ZTcxMjVhNTFhZWZjYWI4ZGUzMWJjZj4KL0NGIDw8Ci9TdGRDRiA8PAovQXV0" ^
      "aEV2ZW50IC9Eb2NPcGVuCi9DRk0gL0FFU1YzCi9MZW5ndGggMzIKPj4KPj4KL1N0bUYgL1N0ZENG" ^
      "Ci9TdHJGIC9TdGRDRgovT0UgPDEyYTcwMTA3YTZmN2NkNGZjMzU3NWJjNjUwNTY1ZTk0MGU1ZTgw" ^
      "NjFiZDFkN2MxNjM5MzRmODg0MjEyMDQ5ZmQ+Ci9VRSA8ZTY3ZmIzNjUwM2IzMmE0MTMwODBmYjhk" ^
      "ZjIzNjBlMTgyODExYmQ0MzU4MWRlMjAzZGJhZmUyMWJjMjIzMzFjOT4KL1Blcm1zIDxjYmI4YWMx" ^
      "YjM2ODBjZGI5N2VlMWYyOGJjYzcxNDU4YT4KPj4KZW5kb2JqCnhyZWYKMCA3CjAwMDAwMDAwMDAg" ^
      "NjU1MzUgZiAKMDAwMDAwMDAxNSAwMDAwMCBuIAowMDAwMDAwMDY0IDAwMDAwIG4gCjAwMDAwMDAx" ^
      "MjMgMDAwMDAgbiAKMDAwMDAwMDI1MSAwMDAwMCBuIAowMDAwMDAwMzgxIDAwMDAwIG4gCjAwMDAw" ^
      "MDA0NTEgMDAwMDAgbiAKdHJhaWxlcgo8PAovU2l6ZSA3Ci9Sb290IDEgMCBSCi9JRCBbIDw3NDY2" ^
      "MGRlMWUwYjYyY2NhN2JmYTE1YTU0OGQwZjY5OD4gPDc0NjYwZGUxZTBiNjJjY2E3YmZhMTVhNTQ4" ^
      "ZDBmNjk4PiBdCi9FbmNyeXB0IDYgMCBSCj4+CnN0YXJ0eHJlZgoxMDA2CiUlRU9GCg==");
    ("user-aes256",
      "JVBERi0xLjMKJeLjz9MKMSAwIG9iago8PAovVHlwZSAvQ2F0YWxvZwovUGFnZXMgMiAwIFIKPj4K" ^
      "ZW5kb2JqCjIgMCBvYmoKPDwKL1R5cGUgL1BhZ2VzCi9LaWRzIFsgMyAwIFIgXQovQ291bnQgMQo+" ^
      "PgplbmRvYmoKMyAwIG9iago8PAovVHlwZSAvUGFnZQovUGFyZW50IDIgMCBSCi9NZWRpYUJveCBb" ^
      "IDAgMCA2MTIgNzkyIF0KL0NvbnRlbnRzIDQgMCBSCi9SZXNvdXJjZXMgPDwKL0ZvbnQgPDwKL0Yx" ^
      "IDUgMCBSCj4+Cj4+Cj4+CmVuZG9iago0IDAgb2JqCjw8Ci9MZW5ndGggODAKPj4Kc3RyZWFtCkwZ" ^
      "VP2xu/elqziii/2ciXegwzi7LLk4V4XyoTGA1ueyLFLjFB2HdJim5uGWXAFvWHDChF1fvdTHfm99" ^
      "1zGNRCZ5YSWRKxEChFpBjAqa0MFiCmVuZHN0cmVhbQplbmRvYmoKNSAwIG9iago8PAovVHlwZSAv" ^
      "Rm9udAovU3VidHlwZSAvVHlwZTEKL0Jhc2VGb250IC9IZWx2ZXRpY2EKPj4KZW5kb2JqCjYgMCBv" ^
      "YmoKPDwKL1YgNQovUiA2Ci9MZW5ndGggMjU2Ci9QIDQyOTQ5NjcyOTIKL0ZpbHRlciAvU3RhbmRh" ^
      "cmQKL08gPDZjMzY5ZGJkMjQ5MmQ2M2ZjNTdhNjhhZjg4OWYzMGNmMzRlMDRhNjM1YTE4YTI3Y2Zi" ^
      "ZWRlNzZkYTMzMDFlODhmNjc3ZDYzMzE1NWE4ZWY5ODYyNzUzN2U1ZDk0ODYxZT4KL1UgPDA1ZmQ5" ^
      "YzYxMmUyNTg4YTc0MTQ1YjdlYzc4NDU5MzQxOWU5NWJiZTZhNjE1NzBjZThhOGY2YWY4NjIyNTNl" ^
      "NzZlMmRkYmY4YTRiN2I3YjIwMWRmMmNiMWU0ODRmMDk2NT4KL0NGIDw8Ci9TdGRDRiA8PAovQXV0" ^
      "aEV2ZW50IC9Eb2NPcGVuCi9DRk0gL0FFU1YzCi9MZW5ndGggMzIKPj4KPj4KL1N0bUYgL1N0ZENG" ^
      "Ci9TdHJGIC9TdGRDRgovT0UgPDc4NTEzYmIzMDIzYWYwYmQ1ZGIwMjVlZjZkMjA4MWI0ZTFjYzA1" ^
      "ZjcwNDQ4MzU5MmQwYTFkYmYwMDUzZWE0OTQ+Ci9VRSA8MDVlNWJiYzFlNDUwYmZkYmM2MjBlZmQ4" ^
      "ZTIwN2JiMDU3ODlmYjU0NmZmOTBjZmE2YzE0Y2VjM2MzZGFjNTRjOD4KL1Blcm1zIDwxNjczZWEw" ^
      "ZmZiMjRiMGVhYzNjNjNmYTI5ZWZmOGM3ZD4KPj4KZW5kb2JqCnhyZWYKMCA3CjAwMDAwMDAwMDAg" ^
      "NjU1MzUgZiAKMDAwMDAwMDAxNSAwMDAwMCBuIAowMDAwMDAwMDY0IDAwMDAwIG4gCjAwMDAwMDAx" ^
      "MjMgMDAwMDAgbiAKMDAwMDAwMDI1MSAwMDAwMCBuIAowMDAwMDAwMzgxIDAwMDAwIG4gCjAwMDAw" ^
      "MDA0NTEgMDAwMDAgbiAKdHJhaWxlcgo8PAovU2l6ZSA3Ci9Sb290IDEgMCBSCi9JRCBbIDxhNWRk" ^
      "ZDI3YzIxNjFlZTQ1YzBlZjk1MjJlMTZjNjhhMj4gPGE1ZGRkMjdjMjE2MWVlNDVjMGVmOTUyMmUx" ^
      "NmM2OGEyPiBdCi9FbmNyeXB0IDYgMCBSCj4+CnN0YXJ0eHJlZgoxMDA2CiUlRU9GCg==");
  ]

let fixture name =
  Mime.base64_decode (List.assoc name pdf_fixtures)

let () =
  List.iter
    (fun name ->
      assert (not (Media_lowering.Pdf.needs_password (fixture name))))
    [
      "plain";
      "owner-rc40";
      "owner-rc4";
      "owner-aes128";
      "owner-aes256-r5";
      "owner-aes256";
    ];
  List.iter
    (fun name -> assert (Media_lowering.Pdf.needs_password (fixture name)))
    [
      "user-rc40"; "user-rc4"; "user-aes128"; "user-aes256-r5"; "user-aes256";
    ]

let replace_all text ~pattern ~replacement =
  let buf = Buffer.create (String.length text) in
  let len = String.length text and plen = String.length pattern in
  let rec go at =
    if at >= len then ()
    else if at + plen <= len && String.sub text at plen = pattern then begin
      Buffer.add_string buf replacement;
      go (at + plen)
    end
    else begin
      Buffer.add_char buf text.[at];
      go (at + 1)
    end
  in
  go 0;
  Buffer.contents buf

(* Rewrite the hex /O and /U strings as literal strings with
   escapes, as other writers store them. *)
let rewrite_literal pdf =
  let literal bytes =
    let buf = Buffer.create (String.length bytes + 2) in
    Buffer.add_char buf '(';
    String.iter
      (fun c ->
        let code = Char.code c in
        if code = 0x28 || code = 0x29 || code = 0x5c then begin
          Buffer.add_char buf '\\';
          Buffer.add_char buf c
        end
        else if code >= 0x20 && code < 0x7f then Buffer.add_char buf c
        else Buffer.add_string buf (Printf.sprintf "\\%03o" code))
      bytes;
    Buffer.add_char buf ')';
    Buffer.contents buf
  in
  let hex_decode hex = Media_lowering.Pdf.hex_decode hex in
  let buf = Buffer.create (String.length pdf) in
  let len = String.length pdf in
  let rec go at =
    if at >= len then ()
    else if
      at + 3 < len
      && pdf.[at] = '/'
      && (pdf.[at + 1] = 'O' || pdf.[at + 1] = 'U')
      && pdf.[at + 2] = ' '
      && pdf.[at + 3] = '<'
    then
      match String.index_from_opt pdf (at + 4) '>' with
      | Some close ->
          let hex = String.sub pdf (at + 4) (close - at - 4) in
          Buffer.add_string buf
            (Printf.sprintf "/%c %s" pdf.[at + 1] (literal (hex_decode hex)));
          go (close + 1)
      | None ->
          Buffer.add_char buf pdf.[at];
          go (at + 1)
    else begin
      Buffer.add_char buf pdf.[at];
      go (at + 1)
    end
  in
  go 0;
  Buffer.contents buf

let () =
  assert (
    not
      (Media_lowering.Pdf.needs_password
         (rewrite_literal (fixture "owner-rc4"))));
  assert (
    Media_lowering.Pdf.needs_password (rewrite_literal (fixture "user-rc4")));
  (* needs a password for public-key encryption *)
  assert (
    Media_lowering.Pdf.needs_password
      (replace_all (fixture "owner-rc4") ~pattern:"/Standard"
         ~replacement:"/Adobe.PubSec"));
  (* leaves a PDF whose encryption dictionary it cannot find to
     the provider *)
  assert (
    not
      (Media_lowering.Pdf.needs_password
         "%PDF-1.4\n1 0 obj<</Type/Catalog>>endobj\n\
          trailer<</Root 1 0 R/Encrypt 3 0 R>>\n%%EOF\n"));
  (* ignores non-array /ID entries after the trailer *)
  assert (
    not
      (Media_lowering.Pdf.needs_password
         (fixture "owner-aes128"
         ^ "\n99 0 obj\n<< /Type /StructElem /S /P /ID (elem-1) >>\nendobj\n")))

(* ---------- wellknown.test.ts ---------- *)

let memory_kv () =
  let store = Hashtbl.create 8 in
  ( {
      Wellknown.get = (fun key -> Hashtbl.find_opt store key);
      set = (fun key value -> Hashtbl.replace store key value);
      remove = (fun key -> Hashtbl.remove store key);
    },
    store )

let json text = expect_ok (Json.parse text)

let () =
  (* loads embedded and remote configuration *)
  let origin = "http://127.0.0.1:4242" in
  let http =
    {
      Wellknown.get =
        (fun ~url ~headers ->
          if url = origin ^ "/.well-known/opencode" then
            Ok
              ( 200,
                Printf.sprintf
                  {|{"auth":{"command":["login"],"env":"TOKEN"},"config":{"model":"embedded/model"},"remote_config":{"url":"%s/config/{env:TOKEN}","headers":{"authorization":"Bearer {env:TOKEN}"}}}|}
                  origin )
          else if
            url = origin ^ "/config/secret"
            && List.assoc_opt "authorization" headers
               = Some "Bearer secret"
          then Ok (200, {|{"config":{"model":"remote/model"}}|})
          else Ok (404, "Not found"));
    }
  in
  let manifest = expect_ok (Wellknown.inspect http (origin ^ "/")) in
  assert (
    manifest.auth = Some { Wellknown.command = [ "login" ]; env = "TOKEN" });
  assert (
    Option.map Json.to_string manifest.config
    = Some {|{"model":"embedded/model"}|});
  assert (
    manifest.remote_config
    = Some
        {
          Wellknown.url = origin ^ "/config/{env:TOKEN}";
          headers = Some [ ("authorization", "Bearer {env:TOKEN}") ];
        });
  let configs =
    expect_ok
      (Wellknown.resolve http ~origin ~variables:[ ("TOKEN", "secret") ] ())
  in
  assert (
    List.map Json.to_string configs
    = [ {|{"model":"embedded/model"}|}; {|{"model":"remote/model"}|} ])

let () =
  (* persists sources in one KV value and skips unreachable ones *)
  let origin = "http://127.0.0.1:4243" in
  let http =
    {
      Wellknown.get =
        (fun ~url ~headers:_ ->
          if url = origin ^ "/.well-known/opencode" then
            Ok (200, {|{"auth":{"command":["login"],"env":"TOKEN"}}|})
          else Error "connect ECONNREFUSED");
    }
  in
  let kv, _store = memory_kv () in
  let published = ref 0 in
  let service =
    Wellknown.make_service ~http ~kv ~publish:(fun () -> incr published)
  in
  let entry = expect_ok (Wellknown.add service (origin ^ "/")) in
  assert (entry.origin = origin);
  assert (kv.get "wellknown:sources" = Some (json {|["http://127.0.0.1:4243"]|}));
  assert (Wellknown.entries service = [ entry ]);
  assert (!published = 1);
  Wellknown.remove service origin;
  assert (kv.get "wellknown:sources" = Some (Json.Array []));
  assert (Wellknown.entries service = []);
  kv.set "wellknown:sources"
    (json {|["http://127.0.0.1:1","http://127.0.0.1:4243"]|});
  assert (
    List.map
      (fun (entry : Wellknown.entry) -> entry.origin)
      (Wellknown.entries service)
    = [ origin ])

let () =
  (* refreshes changed manifests *)
  let origin = "http://127.0.0.1:4244" in
  let command = ref "first" in
  let http =
    {
      Wellknown.get =
        (fun ~url:_ ~headers:_ ->
          Ok
            ( 200,
              Printf.sprintf {|{"auth":{"command":["%s"],"env":"TOKEN"}}|}
                !command ));
    }
  in
  let kv, _store = memory_kv () in
  let published = ref 0 in
  let service =
    Wellknown.make_service ~http ~kv ~publish:(fun () -> incr published)
  in
  ignore (expect_ok (Wellknown.add service origin));
  assert (not (Wellknown.refresh service));
  command := "second";
  assert (Wellknown.refresh service);
  assert (!published = 2);
  assert (
    (List.hd (Wellknown.snapshot service)).manifest.auth
    = Some { Wellknown.command = [ "second" ]; env = "TOKEN" })

(* ---------- shared-cache.test.ts ---------- *)

let wait_until condition =
  let deadline = Unix.gettimeofday () +. 10. in
  while not (condition ()) do
    if Unix.gettimeofday () > deadline then assert false;
    Thread.delay 0.001
  done

let () =
  (* counts network errors, timeouts and 408, 429 or 5xx as
     transient, and nothing else *)
  assert (Shared_cache.transient Shared_cache.Transport);
  assert (Shared_cache.transient Shared_cache.Timeout);
  assert (Shared_cache.transient (Shared_cache.Status 503));
  assert (Shared_cache.transient (Shared_cache.Status 429));
  assert (not (Shared_cache.transient (Shared_cache.Status 401)));
  assert (not (Shared_cache.transient (Shared_cache.Status 404)));
  assert (not (Shared_cache.transient Shared_cache.Invalid_url));
  assert (not (Shared_cache.transient (Shared_cache.Message "fetch failed")))

let () =
  (* joins a running load, refreshes after the caller's interval,
     and forces without overlapping *)
  let clock = Shared_cache.Virtual_clock.make () in
  let cache = Shared_cache.make (Shared_cache.Virtual_clock.clock clock) in
  let loads = Hashtbl.create 4 in
  let gate = ref false in
  let gate_mutex = Mutex.create () in
  let gate_cond = Condition.create () in
  let get key ?interval_ms ?force () =
    Shared_cache.get_async cache ~key ?interval_ms ?force
      ~load:(fun () ->
        Mutex.lock gate_mutex;
        while not !gate do
          Condition.wait gate_cond gate_mutex
        done;
        Mutex.unlock gate_mutex;
        let count = Option.value (Hashtbl.find_opt loads key) ~default:0 + 1 in
        Hashtbl.replace loads key count;
        Shared_cache.Success (Printf.sprintf "%s%d" key count))
      ()
  in
  let joined_a = get "a" () in
  let joined_a_force = get "a" ~force:true () in
  let joined_b = get "b" () in
  Mutex.lock gate_mutex;
  gate := true;
  Condition.broadcast gate_cond;
  Mutex.unlock gate_mutex;
  assert (Shared_cache.join cache joined_a = Shared_cache.Success "a1");
  assert (Shared_cache.join cache joined_a_force = Shared_cache.Success "a1");
  assert (Shared_cache.join cache joined_b = Shared_cache.Success "b1");
  let get_sync key ?interval_ms ?force () =
    Shared_cache.join cache (get key ?interval_ms ?force ())
  in
  Shared_cache.Virtual_clock.advance clock (5 * 60 * 1000);
  assert (get_sync "a" () = Shared_cache.Success "a1");
  assert (get_sync "a" ~interval_ms:(60 * 1000) () = Shared_cache.Success "a2");
  assert (get_sync "a" ~force:true () = Shared_cache.Success "a3");
  Shared_cache.Virtual_clock.advance clock (10 * 60 * 1000);
  assert (get_sync "b" () = Shared_cache.Success "b2");
  assert (Hashtbl.find loads "a" = 3);
  assert (Hashtbl.find loads "b" = 2)

let () =
  (* retries transient failures, then keeps the last list or the
     failure until the next interval *)
  let clock = Shared_cache.Virtual_clock.make () in
  let cache = Shared_cache.make (Shared_cache.Virtual_clock.clock clock) in
  let results = ref [] in
  let loads = ref 0 in
  let get ?force () =
    Shared_cache.get_async cache ~key:"models" ?force
      ~transient:Shared_cache.transient
      ~load:(fun () ->
        incr loads;
        match !results with
        | [] -> assert false
        | result :: rest ->
            results := rest;
            result)
      ()
  in
  results := [ Shared_cache.Failure (Shared_cache.Number 401) ];
  assert (
    Shared_cache.join cache (get ())
    = Shared_cache.Failure (Shared_cache.Number 401));
  Shared_cache.Virtual_clock.advance clock (9 * 60 * 1000);
  assert (
    Shared_cache.join cache (get ())
    = Shared_cache.Failure (Shared_cache.Number 401));
  results :=
    [
      Shared_cache.Failure Shared_cache.Timeout;
      Shared_cache.Failure Shared_cache.Timeout;
      Shared_cache.Success "list";
    ];
  let flaky = get ~force:true () in
  wait_until (fun () -> !loads = 2);
  Shared_cache.Virtual_clock.advance clock 1000;
  wait_until (fun () -> !loads = 3);
  Shared_cache.Virtual_clock.advance clock 2000;
  assert (Shared_cache.join cache flaky = Shared_cache.Success "list");
  assert (!loads = 4);
  results :=
    Shared_cache.Failure (Shared_cache.Number 401)
    :: List.init 4 (fun _ -> Shared_cache.Failure Shared_cache.Timeout);
  assert (
    Shared_cache.join cache (get ~force:true ())
    = Shared_cache.Success "list");
  let outage = get ~force:true () in
  List.iter
    (fun (wait, expected_loads) ->
      wait_until (fun () -> !loads = expected_loads);
      Shared_cache.Virtual_clock.advance clock wait)
    [ (1000, 6); (2000, 7); (4000, 8) ];
  assert (Shared_cache.join cache outage = Shared_cache.Success "list");
  assert (Shared_cache.join cache (get ()) = Shared_cache.Success "list");
  assert (!loads = 9)

let () =
  (* keeps the last good value only for the failures the caller
     keeps *)
  let clock = Shared_cache.Virtual_clock.make () in
  let cache = Shared_cache.make (Shared_cache.Virtual_clock.clock clock) in
  let results = ref [] in
  let get ?force () =
    Shared_cache.join cache
      (Shared_cache.get_async cache ~key:"models" ?force
         ~keep:(fun error -> error <> Shared_cache.Message "revoked")
         ~load:(fun () ->
           match !results with
           | [] -> Shared_cache.Success ""
           | result :: rest ->
               results := rest;
               if
                 String.length result >= 4
                 && String.sub result 0 4 = "list"
               then Shared_cache.Success result
               else Shared_cache.Failure (Shared_cache.Message result))
         ())
  in
  results := [ "list"; "offline" ];
  assert (get () = Shared_cache.Success "list");
  assert (get ~force:true () = Shared_cache.Success "list");
  results := [ "revoked" ];
  assert (
    get ~force:true () = Shared_cache.Failure (Shared_cache.Message "revoked"));
  Shared_cache.Virtual_clock.advance clock (9 * 60 * 1000);
  assert (get () = Shared_cache.Failure (Shared_cache.Message "revoked"));
  results := [ "list2"; "offline" ];
  assert (get ~force:true () = Shared_cache.Success "list2");
  assert (get ~force:true () = Shared_cache.Success "list2")

let () =
  (* never keeps interrupts or defects, and an interrupted caller
     leaves the load to the others *)
  let clock = Shared_cache.Virtual_clock.make () in
  let cache = Shared_cache.make (Shared_cache.Virtual_clock.clock clock) in
  let gate = ref false in
  let gate_mutex = Mutex.create () in
  let gate_cond = Condition.create () in
  let loads = ref 0 in
  let get load =
    Shared_cache.get_async cache ~key:"models"
      ~load:(fun () ->
        incr loads;
        load ())
      ()
  in
  let first =
    get (fun () ->
        Mutex.lock gate_mutex;
        while not !gate do
          Condition.wait gate_cond gate_mutex
        done;
        Mutex.unlock gate_mutex;
        Shared_cache.Success 1)
  in
  let second = get (fun () -> Shared_cache.Success 2) in
  (* The first caller is interrupted: it abandons the join, the
     load continues for the second. *)
  ignore first;
  Mutex.lock gate_mutex;
  gate := true;
  Condition.broadcast gate_cond;
  Mutex.unlock gate_mutex;
  assert (Shared_cache.join cache second = Shared_cache.Success 1);
  Shared_cache.Virtual_clock.advance clock (10 * 60 * 1000);
  assert (
    Shared_cache.join cache (get (fun () -> Shared_cache.Die "bug"))
    = Shared_cache.Die "bug");
  assert (
    Shared_cache.join cache (get (fun () -> Shared_cache.Interrupt))
    = Shared_cache.Interrupt);
  assert (
    Shared_cache.join cache (get (fun () -> Shared_cache.Success 3))
    = Shared_cache.Success 3);
  assert (!loads = 4)

let () =
  (* serves a slow load's result for a whole interval after
     delivering it *)
  let clock = Shared_cache.Virtual_clock.make () in
  let cache = Shared_cache.make (Shared_cache.Virtual_clock.clock clock) in
  let loads = ref 0 in
  let load () =
    incr loads;
    if !loads = 1 then begin
      Shared_cache.Virtual_clock.sleep_ms clock (6 * 60 * 1000);
      Shared_cache.Success "v1"
    end
    else Shared_cache.Success "v2"
  in
  let first = Shared_cache.get_async cache ~key:"slow" ~load () in
  wait_until (fun () -> !loads = 1);
  Shared_cache.Virtual_clock.advance clock (6 * 60 * 1000);
  assert (Shared_cache.join cache first = Shared_cache.Success "v1");
  Shared_cache.Virtual_clock.advance clock (5 * 60 * 1000);
  assert (
    Shared_cache.get cache ~key:"slow" ~load () = Shared_cache.Success "v1");
  assert (!loads = 1)

let () =
  (* drops entries unread for 24 hours, never one still in use or
     loading *)
  let clock = Shared_cache.Virtual_clock.make () in
  let cache = Shared_cache.make (Shared_cache.Virtual_clock.clock clock) in
  let loads = Hashtbl.create 4 in
  let once key () =
    let count = Option.value (Hashtbl.find_opt loads key) ~default:0 + 1 in
    Hashtbl.replace loads key count;
    if count = 1 then Shared_cache.Success key
    else Shared_cache.Failure (Shared_cache.Message "offline")
  in
  let gate = ref false in
  let gate_mutex = Mutex.create () in
  let gate_cond = Condition.create () in
  assert (
    Shared_cache.get cache ~key:"idle" ~load:(once "idle") ()
    = Shared_cache.Success "idle");
  assert (
    Shared_cache.get cache ~key:"daily" ~interval_ms:(48 * 60 * 60 * 1000)
      ~load:(once "daily") ()
    = Shared_cache.Success "daily");
  let get_slow () =
    Shared_cache.get_async cache ~key:"slow"
      ~load:(fun () ->
        Mutex.lock gate_mutex;
        while not !gate do
          Condition.wait gate_cond gate_mutex
        done;
        Mutex.unlock gate_mutex;
        once "slow" ())
      ()
  in
  let slow = get_slow () in
  (* A Location refreshing every 10 minutes keeps its entry. *)
  let elapsed = ref 0 in
  while !elapsed <= 25 * 60 do
    assert (
      Shared_cache.get cache ~key:"used" ~load:(once "used") ()
      = Shared_cache.Success "used");
    Shared_cache.Virtual_clock.advance clock (10 * 60 * 1000);
    elapsed := !elapsed + 10
  done;
  assert (
    Shared_cache.get cache ~key:"idle" ~load:(once "idle") ()
    = Shared_cache.Failure (Shared_cache.Message "offline"));
  assert (Hashtbl.find loads "idle" = 2);
  Shared_cache.Virtual_clock.advance clock (23 * 60 * 60 * 1000);
  assert (
    Shared_cache.get cache ~key:"daily" ~interval_ms:(48 * 60 * 60 * 1000)
      ~load:(once "daily") ()
    = Shared_cache.Success "daily");
  let joined = get_slow () in
  Mutex.lock gate_mutex;
  gate := true;
  Condition.broadcast gate_cond;
  Mutex.unlock gate_mutex;
  assert (Shared_cache.join cache slow = Shared_cache.Success "slow");
  assert (Shared_cache.join cache joined = Shared_cache.Success "slow");
  assert (Hashtbl.find loads "slow" = 1)

(* ---------- usage-limits.test.ts ---------- *)

let signed_in =
  Credential.OAuth
    {
      method_id = "device";
      access = "console-access";
      refresh = "console-refresh";
      expires = 1;
      metadata =
        Some
          [
            ("server", Json.String "https://dev.opencode.ai/console");
            ("orgID", Json.String "wrk_anomaly");
            ("orgName", Json.String "Anomaly");
          ];
    }

let budget_json =
  {|{"policyID":"policy_engineering","ruleID":"rule_astra","limitDollars":20,"spentDollars":15,"scope":"each","per":"model","modelCount":1,"coverage":"models","models":[{"providerID":"opencode","connectionID":"conn_managed","modelID":"gpt-6-astra","name":"GPT-6 Astra","spentDollars":15}],"vendors":[{"id":"openai","name":"OpenAI"}],"inputPriceAtLeast":3,"picked":false,"shared":false,"resetsAt":"2026-11-01T00:00:00.000Z"}|}

let go_usage_json =
  {|{"usage":{"rolling":{"status":"ok","percent":42,"resetsAt":"2026-10-24T17:00:00.000Z"},"weekly":{"status":"ok","percent":18,"resetsAt":"2026-10-24T17:00:00.000Z"},"monthly":{"status":"rate-limited","percent":100,"resetsAt":"2026-10-24T17:00:00.000Z"}}}|}

let usage_service credential respond requests refreshes now_ms =
  Usage_limits.make_service
    ~credential:(fun () -> Ok credential)
    ~http:
      {
        Usage_limits.get =
          (fun ~url ~headers ->
            requests := (url, headers) :: !requests;
            Ok (respond url));
      }
    ~refresh:(fun id -> refreshes := id :: !refreshes)
    ~now_ms

let () =
  (* reads the member's Go allowance and budgets from the Console
     they signed in to *)
  let requests = ref [] in
  let refreshes = ref [] in
  let service =
    usage_service (Some signed_in)
      (fun url ->
        if
          String.length url >= 13
          && String.sub url (String.length url - 13) 13 = "/zen/go/v1/usage"
          || url = "https://dev.opencode.ai/zen/go/v1/usage"
        then (200, go_usage_json)
        else (200, "[" ^ budget_json ^ "]"))
      requests refreshes (fun () -> 0)
  in
  let limits = expect_ok (Usage_limits.get service) in
  let limits = Option.get limits in
  assert (limits.workspace_id = "wrk_anomaly");
  assert (limits.workspace_name = Some "Anomaly");
  assert (
    limits.usage_url
    = "https://dev.opencode.ai/console/wrk_anomaly/activity/overview");
  let go = Option.get limits.go in
  let resets = Option.get (Identity.parse_iso8601_ms "2026-10-24T17:00:00.000Z") in
  assert (go.rolling = { Usage_limits.percent = 42.; limited = false; resets_at = resets });
  assert (go.weekly.percent = 18. && not go.weekly.limited);
  assert (go.monthly.percent = 100. && go.monthly.limited);
  assert (List.length limits.budgets = 1);
  let budget = List.hd limits.budgets in
  assert (budget.id = "rule_astra");
  assert (budget.limit = 20. && budget.spent = 15.);
  assert (budget.scope = "each" && budget.per = "model" && budget.coverage = "models");
  assert (
    budget.models
    = [
        {
          Usage_limits.provider_id = "opencode";
          model_id = "gpt-6-astra";
          name = "GPT-6 Astra";
          spent = Some 15.;
        };
      ]);
  assert (budget.vendors = [ "OpenAI" ]);
  assert (budget.input_price_at_least = Some 3.);
  assert (not budget.picked && not budget.shared);
  assert (
    budget.resets_at
    = Option.get (Identity.parse_iso8601_ms "2026-11-01T00:00:00.000Z"));
  assert (!refreshes = [ "opencode" ]);
  let seen =
    List.sort compare
      (List.map
         (fun (url, headers) ->
           ( url,
             List.assoc_opt "authorization" headers,
             List.filter
               (fun (name, _) ->
                 String.length name >= 6
                 && String.sub name (String.length name - 6) 6 = "org-id")
               headers ))
         !requests)
  in
  assert (
    seen
    = [
        ( "https://dev.opencode.ai/console/api/policies/current-budgets",
          Some "Bearer console-access",
          [ ("x-org-id", "wrk_anomaly") ] );
        ( "https://dev.opencode.ai/zen/go/v1/usage",
          Some "Bearer console-access",
          [ ("x-opencode-org-id", "wrk_anomaly") ] );
      ])

let () =
  (* asks for a config reload once a minute while Console reports
     Go *)
  let requests = ref [] in
  let refreshes = ref [] in
  let now = ref 0 in
  let service =
    usage_service (Some signed_in)
      (fun url ->
        if url = "https://dev.opencode.ai/console/api/policies/current-budgets"
        then (200, "[]")
        else (200, go_usage_json))
      requests refreshes (fun () -> !now)
  in
  ignore (expect_ok (Usage_limits.get service));
  now := !now + 30_000;
  ignore (expect_ok (Usage_limits.get service));
  assert (!refreshes = [ "opencode" ]);
  now := !now + 31_000;
  ignore (expect_ok (Usage_limits.get service));
  assert (!refreshes = [ "opencode"; "opencode" ])

let () =
  (* has no Go allowance or budgets to show where Console refuses
     them *)
  let requests = ref [] in
  let refreshes = ref [] in
  let service =
    usage_service (Some signed_in)
      (fun _ -> (403, {|{"type":"error"}|}))
      requests refreshes (fun () -> 0)
  in
  let limits = Option.get (expect_ok (Usage_limits.get service)) in
  assert (limits.workspace_id = "wrk_anomaly");
  assert (limits.go = None);
  assert (limits.budgets = []);
  assert (!refreshes = []);
  (* has nothing to show for a location that isn't signed in *)
  let service =
    usage_service None (fun _ -> (200, "[" ^ budget_json ^ "]")) (ref [])
      (ref []) (fun () -> 0)
  in
  assert (expect_ok (Usage_limits.get service) = None);
  (* reports a Console that can't answer as unavailable *)
  let service =
    usage_service (Some signed_in)
      (fun url ->
        if url = "https://dev.opencode.ai/console/api/policies/current-budgets"
        then (502, "upstream down")
        else (403, {|{"type":"error"}|}))
      (ref []) (ref []) (fun () -> 0)
  in
  match Usage_limits.get service with
  | Error error -> assert (error.tag = "UsageLimits.UnavailableError")
  | Ok _ -> assert false

(* ---------- reference.test.ts ---------- *)

let local_source path =
  Reference.Local { path; description = None; hidden = None }

let git_source repository ?branch ?description ?hidden () =
  Reference.Git { repository; branch; description; hidden }

(* Virtual scheduler: pending timers, advance fires due ones. *)
let virtual_scheduler () =
  let now = ref 0 in
  let timers = ref [] in
  let next_id = ref 0 in
  let schedule delay run =
    incr next_id;
    let id = !next_id in
    timers := (id, !now + delay, run) :: !timers;
    fun () -> timers := List.filter (fun (other, _, _) -> other <> id) !timers
  in
  let pending () = List.length !timers in
  let advance ms =
    now := !now + ms;
    let rec fire () =
      let due =
        List.filter (fun (_, at, _) -> at <= !now) !timers
        |> List.sort (fun (_, a, _) (_, b, _) -> compare a b)
      in
      match due with
      | [] -> ()
      | (id, _, run) :: _ ->
          timers := List.filter (fun (other, _, _) -> other <> id) !timers;
          run ();
          fire ()
    in
    fire ()
  in
  (schedule, pending, advance)

let reference_service ?(ensure = fun _ -> ()) ?(publish = fun () -> ())
    ?schedule () =
  let schedule =
    match schedule with
    | Some schedule -> schedule
    | None -> fun _ _ -> fun () -> ()
  in
  Reference.make_service ~repos:"/repos" ~ensure ~publish ~schedule

let () =
  (* reads the current editor source by name *)
  let references = reference_service () in
  let source = local_source "/docs" in
  ignore
    (Reference.transform references (fun (editor : Reference.editor) ->
         editor.add "docs" source));
  ignore
    (Reference.transform references (fun (editor : Reference.editor) ->
         assert (editor.get "docs" = Some source);
         assert (editor.list () = [ ("docs", source) ]);
         assert (editor.get "missing" = None);
         let replacement = git_source "owner/repo" () in
         editor.add "docs" replacement;
         assert (editor.get "docs" = Some replacement);
         editor.remove "docs";
         assert (editor.get "docs" = None)));
  assert (Reference.list references = [])

let () =
  (* reads batched references before cache work and update
     events *)
  let operations = ref [] in
  let observed = ref [] in
  let references_ref = ref None in
  let references =
    reference_service
      ~ensure:(fun input -> operations := input :: !operations)
      ~publish:(fun () ->
        match !references_ref with
        | Some references ->
            observed :=
              List.map
                (fun (info : Reference.info) -> info.name)
                (Reference.list references)
              :: !observed
        | None -> ())
      ()
  in
  references_ref := Some references;
  Plugin_transform.State.batch (fun () ->
      ignore
        (Reference.transform references (fun (editor : Reference.editor) ->
             editor.add "docs" (local_source "/docs")));
      assert (
        List.map
          (fun (info : Reference.info) -> info.name)
          (Reference.list references)
        = [ "docs" ]);
      ignore
        (Reference.transform references (fun (editor : Reference.editor) ->
             editor.add "sdk"
               (git_source "owner/repo" ~branch:"feature/docs"
                  ~description:"SDK documentation" ~hidden:true ());
             editor.add "invalid" (git_source "invalid" ());
             editor.add "invalid-branch"
               (git_source "owner/repo" ~branch:"../escape" ());
             editor.add "file" (git_source "file:///docs" ())));
      let infos = Reference.list references in
      assert (
        List.map (fun (info : Reference.info) -> info.name) infos
        = [ "docs"; "sdk" ]);
      let sdk = List.nth infos 1 in
      assert (
        sdk.path
        = Repository.cache_path "/repos"
            (Repository.parse_remote "owner/repo")
            ~branch:"feature/docs" ());
      assert (sdk.description = Some "SDK documentation");
      assert (sdk.hidden = Some true);
      assert (!operations = []);
      assert (!observed = []));
  assert (!observed = [ [ "docs"; "sdk" ] ]);
  assert (List.length !operations = 1);
  let operation = List.hd !operations in
  assert (operation.branch = Some "feature/docs");
  assert (operation.refresh = "daily");
  assert (
    Repository.cache_identity operation.reference
    = Repository.cache_identity (Repository.parse_remote "owner/repo"));
  assert (
    List.map
      (fun (info : Reference.info) -> info.name)
      (Reference.list references)
    = [ "docs"; "sdk" ]);
  assert (List.length !operations = 1);
  assert (List.length !observed = 1)

let () =
  (* lets update listeners replace references and refetch current
     info *)
  let observed = ref [] in
  let reentered = ref false in
  let references_ref = ref None in
  let references =
    reference_service
      ~publish:(fun () ->
        match !references_ref with
        | None -> ()
        | Some references ->
            if not !reentered then begin
              reentered := true;
              ignore
                (Reference.transform references (fun (editor : Reference.editor) ->
                     editor.add "docs" (local_source "/new")))
            end;
            observed :=
              List.map
                (fun (info : Reference.info) -> info.path)
                (Reference.list references)
              :: !observed)
      ()
  in
  references_ref := Some references;
  ignore
    (Reference.transform references (fun (editor : Reference.editor) ->
         editor.add "docs" (local_source "/old")));
  assert (
    List.map
      (fun (info : Reference.info) -> info.path)
      (Reference.list references)
    = [ "/new" ]);
  assert (!observed = [ [ "/new" ]; [ "/new" ] ])

let () =
  (* registers normalized sources for the owning scope *)
  let references = reference_service () in
  let source =
    Reference.Local
      {
        path = "/docs";
        description = Some "Use for API documentation";
        hidden = Some true;
      }
  in
  let dispose =
    Reference.transform_scoped references (fun (editor : Reference.editor) -> editor.add "docs" source)
  in
  assert (
    Reference.list references
    = [
        {
          Reference.name = "docs";
          path = "/docs";
          description = Some "Use for API documentation";
          hidden = Some true;
          source;
        };
      ]);
  dispose ();
  assert (Reference.list references = [])

let () =
  (* derives Git paths without exposing cache operations *)
  let references = reference_service () in
  let source = git_source "owner/repo" ~branch:"main" () in
  ignore
    (Reference.transform references (fun (editor : Reference.editor) ->
         editor.add "sdk" source));
  assert (
    Reference.list references
    = [
        {
          Reference.name = "sdk";
          path =
            Repository.cache_path "/repos"
              (Repository.parse_remote "owner/repo")
              ~branch:"main" ();
          description = None;
          hidden = None;
          source;
        };
      ])

let () =
  (* polls hourly only while a Git reference exists *)
  let schedule, pending, advance = virtual_scheduler () in
  let refreshes = ref 0 in
  let references =
    reference_service ~schedule
      ~ensure:(fun _ -> incr refreshes)
      ()
  in
  assert (pending () = 0);
  ignore
    (Reference.transform references (fun (editor : Reference.editor) ->
         editor.add "local" (local_source "/docs")));
  advance (2 * 60 * 60 * 1000);
  assert (pending () = 0);
  assert (!refreshes = 0);
  let dispose =
    Reference.transform_scoped references (fun (editor : Reference.editor) ->
        editor.add "sdk" (git_source "owner/repo" ~branch:"main" ()))
  in
  assert (pending () = 1);
  assert (!refreshes = 1);
  advance (60 * 60 * 1000);
  assert (!refreshes = 2);
  assert (pending () = 1);
  dispose ();
  assert (pending () = 0);
  advance (3 * 60 * 60 * 1000);
  assert (pending () = 0);
  assert (!refreshes = 2)

let () = print_endline "test_ut_core6 ok"
