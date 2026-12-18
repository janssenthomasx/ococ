(* tls3: IPv6 SAN + cert verification details, Bun-measured.
   Fixtures: openssl-generated, CA/leaf valid 2026-2126 except the
   expired pair (2020-2021). Keys are throwaway test keys, not
   embedded; only certificates. *)

let der pem =
  match Bear_tls_server.pem_blocks ~label:"CERTIFICATE" pem with
  | Ok [ d ] -> d
  | _ -> failwith "tls3: fixture pem"

let verify ~anchors ~host ders =
  Bear_tls_server.verify_server_chain ~anchors_pem:(Some anchors) ~host ders

let ok name anchors host ders =
  match verify ~anchors ~host ders with
  | Ok () -> ()
  | Error e -> failwith ("tls3: " ^ name ^ " should pass: " ^ e)

let bad name anchors host ders =
  match verify ~anchors ~host ders with
  | Ok () -> failwith ("tls3: " ^ name ^ " should fail")
  | Error _ -> ()

let ca_pem = {|-----BEGIN CERTIFICATE-----
MIIDFzCCAf+gAwIBAgIUT35bADbbQWzTfDwvVbsqoSg11rswDQYJKoZIhvcNAQEL
BQAwEjEQMA4GA1UEAwwHdGxzMy1jYTAgFw0yNjEyMTgwMDE5MThaGA8yMTI2MTEy
NDAwMTkxOFowEjEQMA4GA1UEAwwHdGxzMy1jYTCCASIwDQYJKoZIhvcNAQEBBQAD
ggEPADCCAQoCggEBAIwQq8anpZS5aO3GtoOaurPx1T/4RpxDIn3fLj9WGsw8KqKY
m8pnCC7W8wV+uH9uAxcR6Si2xs/cjc2WpEZ/T6oB/szdgva+1S/stiuWzLr8GhqT
g21s0KDRFwGWmz9zrdJX9ZCBdrxLwXIA/1Adk4hAYwYzs1aJG47zJaShfVbYQp+n
d65fzTLsMfcHpt0YXR3ChEEUEnmAN1Qj+B1HYeHMUEhtBGnqtyPBIzT1ts3zj4cv
y6vgI8ibvTr/aIfJdsEtOIxcEg5mSDcHjW+9ePtIrWRCPTg7Zhf1MXc2dzfhbfjW
sYQXKB8u0RU3LDrlqtL1W98hK5HE/hsocanzdIUCAwEAAaNjMGEwHQYDVR0OBBYE
FJWQ6IbPi9YLFZ2kMh9vpHSp0HtUMB8GA1UdIwQYMBaAFJWQ6IbPi9YLFZ2kMh9v
pHSp0HtUMA8GA1UdEwEB/wQFMAMBAf8wDgYDVR0PAQH/BAQDAgEGMA0GCSqGSIb3
DQEBCwUAA4IBAQAt6Qlraxuu8yfj00onBfs2X3yeEmgVbrnPe4l7sBd/H6mToP3O
Cuk9wdolNO6EQ2CAm6QNb0ZfQ5NS22NEmBJJ17WgQ0Qm0gTGLCbx02cgCJ+JRVmx
2WPs71Qb2WjTrvTsysPeQUB6SMIi/o16bkV3i7ynPf3AoBSc/hrauNc4KwDQHCkm
XoIaVzD1pF1u35Ia7EJikMDPAqYMB9ldL13T7n7t5ezuuiyFIJJ4aXNdyHnrDRwc
xzP2OK6HDfsydhMtJGaKCqazgjomcr+90jY/KZ/a3tCKTt5P5ZbANx20XiCNLFx9
/mCOxCFAYbP37tArIm9ryJHrgSBTiUHddgvy
-----END CERTIFICATE-----
|}

let v6_pem = {|-----BEGIN CERTIFICATE-----
MIIDazCCAlOgAwIBAgIUDEBQppuI/NXIf1qB49VTy8I+iEUwDQYJKoZIhvcNAQEL
BQAwEjEQMA4GA1UEAwwHdGxzMy1jYTAgFw0yNjEyMTgwMDE5MThaGA8yMTI2MTEy
NDAwMTkxOFowDzENMAsGA1UEAwwEbGVhZjCCASIwDQYJKoZIhvcNAQEBBQADggEP
ADCCAQoCggEBALffALp8/OX6Bn7Ix4eCdO/7vXM+IeJW8T5hjluzGD9kYztttmR+
Tztjimbnf/pO2R9LGcwitoAfPRh6hGc7wFCWQk0TCVqdf6qGY5TPRF/UWyFPRsmh
deDEuGafnqc57vTIAt0nNTwVOgyYZVVPqghXUJxXRdAumNMpXGiRm3uJqGENcJP4
lDyQ8o7cJvmBsoPJbEnwG0AHxzIED4PpIpLmoVO0Xr2BlCOe34mC57QK++M3bN8X
CHoucPjY0vrD14Uc1SBjLxHhTNgH4nFbp0cs61rzzA7r3B4wnOYPJGreIPa1Skh7
1LsrxtclwstHgOxab1in/GeARic/SZLdHY8CAwEAAaOBuTCBtjBPBgNVHREESDBG
hxAAAAAAAAAAAAAAAAAAAAABhxAgAQ24AAAAAAAAAAAAAAABhwR/AAABggtleGFt
cGxlLmNvbYINKi5leGFtcGxlLmNvbTATBgNVHSUEDDAKBggrBgEFBQcDATAOBgNV
HQ8BAf8EBAMCB4AwHQYDVR0OBBYEFBx/gTYaDlIRGsn/LWNaaeh7AxyrMB8GA1Ud
IwQYMBaAFJWQ6IbPi9YLFZ2kMh9vpHSp0HtUMA0GCSqGSIb3DQEBCwUAA4IBAQBY
Z6zSfK4xXw4lkU0sVPxb8VOs8bMZbPrAUHee3rRyicNQhSwLCxQfwn+crjUAsOqd
emP3RXRkIICHJPhmTWMTrM/7ow3Olwxdvy5ko01wRKeIKjz2HolIDcDTvbxTai45
kancnYkbLWmjCpLJQr4qfU7M+epoLeIzXSvNLRSJYYzH7ra1U93Ryakb0WeFn7yT
Xbd0JRFv2vU/9PcBQMl1YsvY6zUcOY/+wqExtFp9wxo+w5Wvw8kJWBw21hAGNCFm
VmeQiC0EF6MPNUrP3qaKgA60XNYv336kTsPwGs2VAeAyKLgP74/pIR8yR7Tc3sMR
7s1xEHwlKtCBH3zYCVbg
-----END CERTIFICATE-----
|}

let wild2_pem = {|-----BEGIN CERTIFICATE-----
MIIDJzCCAg+gAwIBAgIUDEBQppuI/NXIf1qB49VTy8I+iEYwDQYJKoZIhvcNAQEL
BQAwEjEQMA4GA1UEAwwHdGxzMy1jYTAgFw0yNjEyMTgwMDE5MTlaGA8yMTI2MTEy
NDAwMTkxOVowDzENMAsGA1UEAwwEbGVhZjCCASIwDQYJKoZIhvcNAQEBBQADggEP
ADCCAQoCggEBAKbypj2UTZ9E38xiHCy9BO3qomdGWpVkV30aF/QAFMtTAQfoah71
4xKZDuUyQdXGRI7Aw9DN7263UQ1NYsjyBNZ1AowmjGub1s8N3sMFCZVAqTeTMkzE
HEK+2IxYCmMjbS8mkoCXa2/he0XTTGtQSNscM5u3ZwZmWfp2H6k/q82XptocTw5T
CW2F68MImGvp1xGWq/a3+6tIuRnYdShm2YKHYsJVs1PZNhxiAKrZQouanCjiPxti
o19rIgzSRrPjx1FqOyJXeH0CudWZZz7+CYxcOfBbC/MHw+wlutvGRHa7R2+VKiQA
tWPxndKz4WOnlWUQnDLOjApZLfbBhTHLXfkCAwEAAaN2MHQwHQYDVR0RBBYwFIIF
Ki5jb22CCyoubG9jYWxob3N0MBMGA1UdJQQMMAoGCCsGAQUFBwMBMB0GA1UdDgQW
BBTKA920c8okB9SaA+yI3vWM6XAswDAfBgNVHSMEGDAWgBSVkOiGz4vWCxWdpDIf
b6R0qdB7VDANBgkqhkiG9w0BAQsFAAOCAQEAPZHDeTE6bljH9YTYRUKRpf5Mm9pq
yeyTeOHPa/iYkX1abgvMw+SqKKXtsUzLjEeL6Yr821kMQWAAA6ok+Z9hEQO2NvUI
Ni70q5atTTrbpT7Ax2am5I8QqGNyJKjatf4TNyH+oTxn54GQasgEPWg8bRiPZ0uP
+/xfmYgWlD3RPBIyDusIDMATMMixMyJ5jmWLehdqCV9mxggO/MdS6gLdNuC9riop
vUP3S6bmfiDfn0c5mdJ1r+TEibKCrs1Cu4fhMIPtKSiirXhgdzsTmT2iQgd9EOv3
01bcsfL+0JuyfFqTys23ejFg4AivdPwV+6hs4D+sxKWQAoL96mzd7T4m+w==
-----END CERTIFICATE-----
|}

let partial_pem = {|-----BEGIN CERTIFICATE-----
MIIDIzCCAgugAwIBAgIUDEBQppuI/NXIf1qB49VTy8I+iEcwDQYJKoZIhvcNAQEL
BQAwEjEQMA4GA1UEAwwHdGxzMy1jYTAgFw0yNjEyMTgwMDE5MjBaGA8yMTI2MTEy
NDAwMTkyMFowDzENMAsGA1UEAwwEbGVhZjCCASIwDQYJKoZIhvcNAQEBBQADggEP
ADCCAQoCggEBAK1K6lTPUekpWv7YfjI9m6xnyG/TAxuOY5R2CMK51Y4SG1YY9E5D
/wrrGFTDFeepapckUZautiVKpdk+luL9KSeT2fg8KnFs4YNXP1g+G7aGBCNU0o41
Zjp4XYvVts/xU/INSanMInTdACGdBKFoacj1cu29zjn9QhQmucov0BSqAJPhjdo7
A82CmxJstSIMogjiGQltEuUdaC/RPh8N4IiNN7PfSVzqUepMJQgZx0bT/oRZMlhi
2+GfM7VlEFSOti2LzNE2mDLGR/GoQWvjkIIQPk57gXE11MvsKbjJ1ai44hAGRi6z
pIA62+xTR6As6kPDVe3UBM0yveFfYf7F2EkCAwEAAaNyMHAwGQYDVR0RBBIwEIIO
ZiouZXhhbXBsZS5jb20wEwYDVR0lBAwwCgYIKwYBBQUHAwEwHQYDVR0OBBYEFC++
Mc7wmBxsa6v4YW+IkE/c78YCMB8GA1UdIwQYMBaAFJWQ6IbPi9YLFZ2kMh9vpHSp
0HtUMA0GCSqGSIb3DQEBCwUAA4IBAQBkjQcX4C6G9hjb9PMzOP/VKuenyhL+HA/j
dpWjWF07KSldoS68MyMat3RDt+BDM/1729+ojL1zpoCPpCTir1qGBX10R/stru4Q
6HU3f97ZgMk0iyw3Het2aOKy/Lqrm0AWO2IMrS2xXidacsFOAX4YJ7CpOlqU7N48
Uq306V92gmDmuI6AqnkRFWc8MQTGU2gf3FKr9S3mxm3vmY6L9yJlGjOduDmp/y0g
GwfCp6Wa4MeLSvVvdsQhF38EfxbVjPqP26J5m+o33NE2Ekghtnw+UvFDQa7KwjA5
m42HcQmQXYWMUSxspLryh7jgBSRsVFgf/a12GDdskkPlnostuabY
-----END CERTIFICATE-----
|}

let idn_pem = {|-----BEGIN CERTIFICATE-----
MIIDPTCCAiWgAwIBAgIUDEBQppuI/NXIf1qB49VTy8I+iEgwDQYJKoZIhvcNAQEL
BQAwEjEQMA4GA1UEAwwHdGxzMy1jYTAgFw0yNjEyMTgwMDE5MjFaGA8yMTI2MTEy
NDAwMTkyMVowDzENMAsGA1UEAwwEbGVhZjCCASIwDQYJKoZIhvcNAQEBBQADggEP
ADCCAQoCggEBAMeVGQud59fvazksRFvjcxRHWfOld8XVPvlPTrI4ZGEqJ4rmc+m1
f8kFVPkyy5TVb7BiqTta0kTfIu3Gmp0BGDgWr4dE7LoBP7TssqNy1bDMPZSUKawG
IJcXwLoE6bOpkYJO9hZHhqRjLUJrA+FwZGw9vVIMXdK1ZJ+hAiC5A9mg5eZjaT6X
8dymxAkaw92azsc46azNWVJugMnaNp9gmLTVNruK6bAXR9JDyTlP+1ehnVDUH4hI
eWi5yJIBYbvSsFwe8hFseHEoCDZhGGMhLLYazkUyKlpUUKNV0oN6eU8JUOvECmYF
te5Spy0L3OtIF7dJ+R8o526AI0NDuUqnAsUCAwEAAaOBizCBiDAxBgNVHREEKjAo
ghF4bi0tbW5jaGVuLTN5YS5kZYITKi54bi0tbW5jaGVuLTN5YS5kZTATBgNVHSUE
DDAKBggrBgEFBQcDATAdBgNVHQ4EFgQULvd3pHasbpeLxtLvZmauGqAFSkcwHwYD
VR0jBBgwFoAUlZDohs+L1gsVnaQyH2+kdKnQe1QwDQYJKoZIhvcNAQELBQADggEB
AIPJaDLPl9rkfkSb9gdHqG6ibxNr5Q31zIc6WLb/B2iD1ce/Cjsgn0g0cKQRld+P
3ePNe9nL9WwW1tJeUC+HQCyD3lWOsu0GeT8jRXRt0peAp4eLwtkT+MOqUAaS+7PQ
Y3/t3eZIIrT3wlKvTMNmBkESsmKPLFbrUBhwB47n+0Emmgqb2Ip5YNbKREnAMiB6
1nbyuAeAkg9FM7HOXbdd2+RBit5ht2/dXPUFFjlSedJrmt3QDzRmgtSSRbt11iKN
rqHL9vACMWcfuLLMldR947j3EReywlsCeLcN2PnSLFdZwQSBfxhkmPccbrFCwgCb
kFJ/XPNNqlY4gRMyTAx5xVo=
-----END CERTIFICATE-----
|}

let noku_pem = {|-----BEGIN CERTIFICATE-----
MIIDMDCCAhigAwIBAgIUDEBQppuI/NXIf1qB49VTy8I+iEkwDQYJKoZIhvcNAQEL
BQAwEjEQMA4GA1UEAwwHdGxzMy1jYTAgFw0yNjEyMTgwMDE5MjJaGA8yMTI2MTEy
NDAwMTkyMlowDzENMAsGA1UEAwwEbGVhZjCCASIwDQYJKoZIhvcNAQEBBQADggEP
ADCCAQoCggEBALZ+hiNq4+cX7JYEOL5MyKEh6HcfTOXRaoaxpOoNFyE6+VqQ9P1z
Riryf4t7uUjt8Zuayv+bqC5MOw+VIPRY19OHnQzxXXzEc7PdUTOOn11Es+JTN0dd
U6S52Z+buaoY+qfk1nUlAwNJWSwI8zxJjqrB86sAWV+TGkn6sHe2r9ZCz0dAWbu8
UzvLw/Cfj86eQo/4rYlkm5Cjjn7MaZ9aoXl9oMKlHoy6KF2gsv9bqhXiuO1AkMbl
/kLdDcTHemcxOiJT/j6EdGyLo6Z79efqZS9hmTLsJtdSpdSRq48bteQBgtvMxyfr
i1SVA7qc9OjQh1Eht/gJuBvKU9nsujkH68ECAwEAAaN/MH0wFgYDVR0RBA8wDYIL
ZXhhbXBsZS5jb20wEwYDVR0lBAwwCgYIKwYBBQUHAwEwDgYDVR0PAQH/BAQDAgUg
MB0GA1UdDgQWBBSokExKEyCAus/dSEgqNIHtR/Y9nTAfBgNVHSMEGDAWgBSVkOiG
z4vWCxWdpDIfb6R0qdB7VDANBgkqhkiG9w0BAQsFAAOCAQEAP0D+kMPIOGOyuhXI
bBgkGezWrZZZUHz95kzWqS5/F0pwC4RRj2Y5aazPWOs4DczZ8HTJNEfFoeXRcvP0
mC6ywBtljOD2PX3xjb9rJuBOxpMPvbfeDXlZlB4oXNCGFeDNmCGS/agMLIvlz3Vf
qUymdEquPxtMPGvx9xj6eV7JljDw6lcz2fmZyOak5K7ranpQRD94PHBBBSBW7QUg
gOPxTzepduaLzAGE8wD9/BdCyoW6acUdW8oRbV1RSyD7ox9e7x7NJMYQKYw3eSuG
ivDCLUe5VGcSmVfv/+87Srq4VbIojBcktKobmVIJN90q44550xY7cGcTR2NKGy+8
Wr7f1A==
-----END CERTIFICATE-----
|}

let crit_pem = {|-----BEGIN CERTIFICATE-----
MIIDLzCCAhegAwIBAgIUDEBQppuI/NXIf1qB49VTy8I+iEowDQYJKoZIhvcNAQEL
BQAwEjEQMA4GA1UEAwwHdGxzMy1jYTAgFw0yNjEyMTgwMDE5MjNaGA8yMTI2MTEy
NDAwMTkyM1owDzENMAsGA1UEAwwEbGVhZjCCASIwDQYJKoZIhvcNAQEBBQADggEP
ADCCAQoCggEBALLQERw8MopruQ3E4kiHKa+u22pYqlptbmfjsfu1HrFx3wMeOf/U
65mqguA155GNYEG5WifEAKvUiW2tkkzMXUU8sTzOM6jaHUDzAGbZ7hhKdtCam/h8
JSgmorKeCyq6FORbF9wNkBbEBLAJXl1tejXQxKLSYxbQhbJ4wZu97UuPv6oWm5Vu
vfMqy4hYLswGrkdrf91FX/lT4+HLEj6ZNh76b6NpWsGYDH9hDn52ZC6tufpaq5SJ
eo10gRSAikJiAbXWwG28eIGTeABY5i4nn1+QVixUdCok4PpCsAeTq4CjgPDdcmV8
3QjQT4Dy8DXYIlDt36UY8uneZmVAekXmBgUCAwEAAaN+MHwwFgYDVR0RBA8wDYIL
ZXhhbXBsZS5jb20wEwYDVR0lBAwwCgYIKwYBBQUHAwEwDQYEKgMEBQEB/wQCBQAw
HQYDVR0OBBYEFOpNqeWWzbgJGgzVbTDfeMUZogI+MB8GA1UdIwQYMBaAFJWQ6IbP
i9YLFZ2kMh9vpHSp0HtUMA0GCSqGSIb3DQEBCwUAA4IBAQBTnH8hs+cjta9be6zA
iVbrjzVzwBp39FnvPocbCM6EcTtEcpaGmqdCztidwEhD31oJj2Gu1wkmK9ag03nZ
9z0eTyoKrTJQGNuT/3gjFQ4XgeRsdOeCK55ogunf1hty1us8AyV2FF+oZZ7m0kJL
g2zAzT+R3M5ce8C5U6DzEhcigkuJbvDsyD3bvDHOIPsUY6C4h23fPEGQFA3CLqKs
kEOWw0MygGYoAnI1DNE/SqwgNHS6MBNvdaAixgWmr4hTZXK8MgqChvl0CD9zumn/
4MyGBYQKKOkfBB/5IXt1R6WfwD4bPWG7m28B6N5zuny4+07AKCDOPL+GUbHWCCv5
thSM
-----END CERTIFICATE-----
|}

let trail_pem = {|-----BEGIN CERTIFICATE-----
MIIDITCCAgmgAwIBAgIUDEBQppuI/NXIf1qB49VTy8I+iEswDQYJKoZIhvcNAQEL
BQAwEjEQMA4GA1UEAwwHdGxzMy1jYTAgFw0yNjEyMTgwMDE5MjRaGA8yMTI2MTEy
NDAwMTkyNFowDzENMAsGA1UEAwwEbGVhZjCCASIwDQYJKoZIhvcNAQEBBQADggEP
ADCCAQoCggEBAOsXXFQeYIdVpMgZTRafEY1tmGTbzZRln5lX0sJFs57kCEtRlsJA
ZE8XMb5g1J8G+n6Pm0lF0S/eQhUWDhg8jMHnP5j5SLpSTsFzFpY08g06rwhqpOz8
sViHuqR9cVh2nsrhqy8dnaP28oh0thBhC/h56VGayDmSTFlvHOTbIIYuzyAib/6f
v+Cziow4DWMSzTeggndZPLfZXRVmQkqimtRdUAoWWUWAqvss+4v5NlBjE+VOTTGt
GRRafOjhTSMgsMUgj4rJYBap73eoIwJ50aEURITUx35R+ChkItUicH+9G9XVXpK5
ki61AjigIiJA7wZ3P/wwawpuQ3Xrsxm6EdkCAwEAAaNwMG4wFwYDVR0RBBAwDoIM
ZXhhbXBsZS5jb20uMBMGA1UdJQQMMAoGCCsGAQUFBwMBMB0GA1UdDgQWBBSwnHAB
+qKNZqCko6YbJNnSHQDlBjAfBgNVHSMEGDAWgBSVkOiGz4vWCxWdpDIfb6R0qdB7
VDANBgkqhkiG9w0BAQsFAAOCAQEAamNEgUpyr/MJTY538ULYQtXxRn3cw8YT2XzG
8rI7fT0Ln85t+9q1vTJHUNpV0C+lLHiih3CIbxJjEVGsJdlGn+bSgneYNK1tTr18
Jagj9ZzUfmglurBFSbnpCeuC+GGVBaydsWP9ixpQuAxbGL7RlrF4qd+xdx+HAyjJ
wF8Q8ud7bxbUj0JZwJeVwGnrcO1NwfFxHngQBawPiDIhs/lXT7EN/yORlsNKGYYs
Qmnl39NVCvSQcqQrpOAD8aSPDta9IZ6U5W3MDH0I1gD15Zmr5sIPJwt6CmXnYYtN
fNjQPou/ilFyVzM2uSV08nrIjqv+ni39bwc4Oil0Mi9d+pMyAQ==
-----END CERTIFICATE-----
|}

let nc_pem = {|-----BEGIN CERTIFICATE-----
MIIDMzCCAhugAwIBAgIUDEBQppuI/NXIf1qB49VTy8I+iEwwDQYJKoZIhvcNAQEL
BQAwEjEQMA4GA1UEAwwHdGxzMy1jYTAgFw0yNjEyMTgwMDE5MjRaGA8yMTI2MTEy
NDAwMTkyNFowDTELMAkGA1UEAwwCbmMwggEiMA0GCSqGSIb3DQEBAQUAA4IBDwAw
ggEKAoIBAQDNGfUB9Plv/zzLdws+H/h/wHh1yKwWCoSNSap4xCHCr/K64sp442xB
uAQFmQQbhKOY+0pzGdwADHWmvE/FrfI1kDBtiHGXAGBSMEpUPVJO+tErL9AEioEY
F/ItZlb+QcSRMt1oKrt7S1QFU//ofZ2JgIVSMySfV8VYKn3DECLxRIxpTPLpESKU
js+SFuhFKe8TRDysMd8pyZ2q/cCIm4CKvUfum7KS7SGhc/r1x1bU3OebhwAle0/V
bT7C63zHx++7DnvJXs36nBgWAFaWxlh0opnzLn3SkPkks8zLVmYhRYnd9cxY9Ffm
cMCAwCgKYJtskL5S8e397VUiUeYa9QIVAgMBAAGjgYMwgYAwDwYDVR0TAQH/BAUw
AwEB/zAOBgNVHQ8BAf8EBAMCAgQwHQYDVR0eAQH/BBMwEaEPMA2CC2V4YW1wbGUu
Y29tMB0GA1UdDgQWBBSwTSQX7CCyjHuU+OLh1xW02RgT0zAfBgNVHSMEGDAWgBSV
kOiGz4vWCxWdpDIfb6R0qdB7VDANBgkqhkiG9w0BAQsFAAOCAQEAbtQ96C3moVhR
aX5/YwjkjwY/GG82iHWWp7+whbSzkThWXCGXcdZO6MFKMI1AxrXiHc/wz5Ud6qh6
UDw/d45Mn9qH4ozX4gAxt5bVRezk+erJ7VfyaOIuA9YGTDpcSdWobVS+YhvQAZoO
1rFhqpNa6nGcrwJiO8WusbGp05+OlKky5HCyEoMU6MI1H7KctIOrZqA8GBgDsWhV
B+A0B84mVJqz2/6E3/cYTErz0mpY6kt8KG8jbjInSo685DTsbnIihJy9Gk2TJk68
bnIAjgTohcsBIoOKz1F13WSPhIPDjnX+V8wYtYLYl0VXH2xxFFXMX73o7PsfUPuW
tM2oBptUcA==
-----END CERTIFICATE-----
|}

let nc_leaf_pem = {|-----BEGIN CERTIFICATE-----
MIIDITCCAgmgAwIBAgIUTNemUcsGhsytEoyJJbh+6wmBx84wDQYJKoZIhvcNAQEL
BQAwDTELMAkGA1UEAwwCbmMwIBcNMjYxMjE4MDAxOTI1WhgPMjEyNjExMjQwMDE5
MjVaMA8xDTALBgNVBAMMBGxlYWYwggEiMA0GCSqGSIb3DQEBAQUAA4IBDwAwggEK
AoIBAQDU6gD1v7V/jQP2BM5U5ZB0G7KnRseIXx/VJ4bKI3roTavq8Pbu7awnKRCT
Q2SZ/VUQPpZW43Jk5awo8tcYsm+W1EEl9eOL7LZ/qRJKcden1B9jbVzalTbmlWiv
75cP6Jpmqeh7jU18XIy8BeZS92HAcKge5WUuNU7LlPgp76F3K5OL+Vuxiw4uk+RY
ZBYsGo29D09dzcizbU+4sLGYJtGtmwGyZgqN1IfU+1r3GRyoAiLTxDQsAvs3vUzh
MBTVs9KXSbe6t3+6sTjUe/BEOu7DY7IsaD00arpagOg72OrOWGPBMSeZIpMnfRtY
+KVnOm9scfQnM44qpZVFje5tLPmHAgMBAAGjdTBzMBwGA1UdEQQVMBOCC2V4YW1w
bGUuY29thwQKAQIDMBMGA1UdJQQMMAoGCCsGAQUFBwMBMB0GA1UdDgQWBBQROZKu
G199gg8cs5Yd93mreBzjxDAfBgNVHSMEGDAWgBSwTSQX7CCyjHuU+OLh1xW02RgT
0zANBgkqhkiG9w0BAQsFAAOCAQEAjJGjTlVj2mGvMfyrYL6ypCH32p+CjhOnzf1z
PBVQ0ODarU2QWlSALLYpFdjuOYK+CnVuId5ataBFW9sVjBDWjnWbngFX6jSHBJkH
ASuU0J4cQANtnPGEkJs8ctg72jLoDpq2WKDyHOFHrHoBs4tV7wpYAA8bxbjq52zV
RXgNjbVB0NWvKgc4OpEgnFGgsuvvUWiqK4va0sDKj7MwcxGUOqDe0S8L7d8PzZvI
DW9SvApjUfTVlIB8yLNZlrT2YvJuWZMjfvbo9Qql4zsUCXEUW/kLh5aRBcVwRtOY
vl56LZJVu4/uZTj7UcPE/HDHwfEKer/sySnF7EsbjFEQvt9Z7A==
-----END CERTIFICATE-----
|}

let ncip_pem = {|-----BEGIN CERTIFICATE-----
MIIDQTCCAimgAwIBAgIUDEBQppuI/NXIf1qB49VTy8I+iE0wDQYJKoZIhvcNAQEL
BQAwEjEQMA4GA1UEAwwHdGxzMy1jYTAgFw0yNjEyMTgwMDE5MjdaGA8yMTI2MTEy
NDAwMTkyN1owDzENMAsGA1UEAwwEbmNpcDCCASIwDQYJKoZIhvcNAQEBBQADggEP
ADCCAQoCggEBALid30MOj7z7Rw33LvXY972TnpMvq+WI740DOcpk8pH3nzjAzL5h
9ecQFUo0CyINiLMPkAC8FMmD9jkbBBRkhJvTTi4+4qICyk9lakq7DbFXlCSv4IYA
s2UDeGTGwR7W6smah3MgAHhxpWYuq6AHRVnxqpv8rJrfj4E2q3+fp1BJVPeAcAWP
OkQaA08/Z3The6RSK8xFDWGpPaz2Tr7f8i/xUrVJ60b77pdekvKG2U3/qyxuOzQo
6lpYAEiDNsOlrnp4oVveTudV5zptMua/0VQtWHmGP+fPL5I5KcKAdJqgXzVmkb+x
PilJ2CuJqBisktBTzAM3R4q2Sm7mTTjZlsECAwEAAaOBjzCBjDAPBgNVHRMBAf8E
BTADAQH/MA4GA1UdDwEB/wQEAwICBDApBgNVHR4BAf8EHzAdoBswCocIwKgAAP//
AAAwDYILZXhhbXBsZS5jb20wHQYDVR0OBBYEFH5BZbbShG28hrCrLAqcvXIhACIq
MB8GA1UdIwQYMBaAFJWQ6IbPi9YLFZ2kMh9vpHSp0HtUMA0GCSqGSIb3DQEBCwUA
A4IBAQB5tb7gtchPcFyUk0bMpzTYKpllVlWmfAfBGEpbg3ynPzZkoJmNOk2jteqt
dKMODx3d9RN4mgzTODyQ49SNOWKf0lajt6iaa3bLviy5lsDB7cTs+ZEN5gdcnhhv
sToo6hWXdovG+xsK9bVwcCWbkttZ1cHLc44OExK0V2afjgIyGAQjmJjSuekEiTG6
c3lqSA9kNYk7vPMLoXo8CdcRMx2IkZ+9DM4nJwPBBT0aUXT1n0ra//sYjNr5voJm
99WT7vvmfVV8DxcgTuW+JY/2kUSdVnDFpBJZzmhkD84EyBXVroqOrWIOqOBTWZVy
uk0sJk3zuAKqMBx1+dAM6l81wsuY
-----END CERTIFICATE-----
|}

let ncip_leaf_pem = {|-----BEGIN CERTIFICATE-----
MIIDIzCCAgugAwIBAgIUd3+j/LyTZwIPMfsTDuUnZkzI+rAwDQYJKoZIhvcNAQEL
BQAwDzENMAsGA1UEAwwEbmNpcDAgFw0yNjEyMTgwMDE5MjhaGA8yMTI2MTEyNDAw
MTkyOFowDzENMAsGA1UEAwwEbGVhZjCCASIwDQYJKoZIhvcNAQEBBQADggEPADCC
AQoCggEBAN699GO5tiF9h5VE7y00VzFd6qzBhyTYCMJILslIT2hKbm/SWTj7sIy0
tc8VAwhz/8M5PLkpXE3jhwmE3Ut9O6XRZS4+AfKYXifbIQ23DiG/l/mVmeYZ4gUa
mBkianMYIYnpm7lkQIFE3ayx2UkZST8tHj9nxrhr4xL0IUiq7StusJWrXNacdi4F
00su63p63KRcqrJWmv0OKl2lC9Wh7idnsz3MorrX2+MUw7qJ9Wo1DRXnNaHfkOh8
GJczkeRJ3dyuceExkWpRPcZa5OmV9XjwrnLzEMcaKrtHSDO+G0x58wUL1dvvDlfs
Ezziibdu5x6D4f+9vW1fT2oRDEYBh9sCAwEAAaN1MHMwHAYDVR0RBBUwE4ILZXhh
bXBsZS5jb22HBAoBAgMwEwYDVR0lBAwwCgYIKwYBBQUHAwEwHQYDVR0OBBYEFIBJ
UM6Zsw8WDftt4JtXw4bav9g7MB8GA1UdIwQYMBaAFH5BZbbShG28hrCrLAqcvXIh
ACIqMA0GCSqGSIb3DQEBCwUAA4IBAQA/gOop9SfPch/p+ffoGrYFRTHlQgbXRxIx
CzLcw7QoOoM9OxlVIOszAPVDMjOadYpfnkMMSLVgUzhF3beCRU5q9HbmmG7sw82h
giIyiKzTNVzALBYBLYBQi7JAm4e6I3jmxaehU28rEvewX3e4BrD1g20+wvWp0+8g
GjPMszEkqALPJ4Pz88vQHLBhoufVGTXVcXW1bQ/xrbeLnYrEbUdk+sjpXTFDWLUB
SN5zEGeWBCQltVgooolOcYPAm8AMiItGCPDNHWsViUhaboyzGF50WzktB8WortVM
E/cKBqewvqBqgOGEHIkfpwBuj2B7b5aNZUl2Lfv8cyIY6UMf0bfc
-----END CERTIFICATE-----
|}

let nokuca_pem = {|-----BEGIN CERTIFICATE-----
MIIDFjCCAf6gAwIBAgIUDEBQppuI/NXIf1qB49VTy8I+iE4wDQYJKoZIhvcNAQEL
BQAwEjEQMA4GA1UEAwwHdGxzMy1jYTAgFw0yNjEyMTgwMDE5MzBaGA8yMTI2MTEy
NDAwMTkzMFowETEPMA0GA1UEAwwGbm9rdWNhMIIBIjANBgkqhkiG9w0BAQEFAAOC
AQ8AMIIBCgKCAQEAzpty5dTRSurSza17f7F4fazRTZRSbDsL1PmttLqNyLyEkDvJ
5w7KyCc4f37mJH0nWBFm6BXQrwiJGIn7k3eG2CktwaPF9yGGXqauIAP2JvKhZaMd
fwpm11MVbc+RkaApGvGb3J4Ru9NaIywbXel0mHPZjeIxVWaeWv4N0dP445kVZY4z
WSp7oGiqc0+/yIn8HWvEuzaaQLBFBKwPO+M+cqqi/ZU0NwPPP0bZX6xL9k0rRPLv
YciRRjD/Kqx/9Y7dVIMBSb1X07RSTHQEkJmzkrN+DKYfRhFuTREOYu+4rIw/kgTW
909zi50YnX6uVKnCPsY5Vsqh2lDVceDqTweZxQIDAQABo2MwYTAPBgNVHRMBAf8E
BTADAQH/MA4GA1UdDwEB/wQEAwIHgDAdBgNVHQ4EFgQUR56KmXklLQoXJ9FqKWtd
K9QV/w0wHwYDVR0jBBgwFoAUlZDohs+L1gsVnaQyH2+kdKnQe1QwDQYJKoZIhvcN
AQELBQADggEBADtSKPaZGN3Rc5GgCnLtnpWE4A4X5XSkVFBclX0Zm6AxOoTcm/Jt
inHEPxgs2ZXXwN+f1MqF5jaaUrPsQpXYFFY4Zz7g2Eza1G4SxxXuTPtv9W+a9s4q
gcNCfzDGASUvfw9NBIzI3hM4YqbS+SeQyGmJIiU/ynU4nBJQbKXenJYdihOc4djv
dRoTtr17L+LyEy7OCbCDWcZjWZ1e5cUVs5Y7kVFHXGOUb5gl8kucnCcjOJhFMjja
Vq04hP0TOXrTe1LdEbe4vH+VLOhYg5YIlg3Qk0KuGeCToABk/jSw286FOu9wCNQE
9IzeYG7bKyASn3LPqYDy3OR2CcX+crVb6G4=
-----END CERTIFICATE-----
|}

let nokuca_leaf_pem = {|-----BEGIN CERTIFICATE-----
MIIDJTCCAg2gAwIBAgIUDK6hU1edbfEYWnhCeWmKwM6MLU0wDQYJKoZIhvcNAQEL
BQAwETEPMA0GA1UEAwwGbm9rdWNhMCAXDTI2MTIxODAwMTkzM1oYDzIxMjYxMTI0
MDAxOTMzWjAPMQ0wCwYDVQQDDARsZWFmMIIBIjANBgkqhkiG9w0BAQEFAAOCAQ8A
MIIBCgKCAQEA58htM2B83nG88JxWjGQFr/9wZ250PbiHlcHbTo3K2YzV+kmoPp/j
G92/0NhurL6gaTRZrm/XPQ9g9+Eso4Gmq6GM47Yblt3MObnzkx+Egjn2aneMA0sG
tIvkOTdPLJCm2bOSgvXFn7jTV/SkfhbFllloCvhsXvHPzKjOHjCnAY3c9KIoZOFe
8AO/DjhPGMgdyvR2DTkFcHKFMz8OkkQx7YcwauSFysva9/53lB8hkGDwvz6d5UkN
+ee9C+uiED7n1HnYF7HHm4TpdB0qOEGe6kRkFbXRyCLRKt7+GrbaRhWumKORsdgS
gCpJdD4R7qBKoGDAFxJR6Ek86TAWjGZazQIDAQABo3UwczAcBgNVHREEFTATggtl
eGFtcGxlLmNvbYcECgECAzATBgNVHSUEDDAKBggrBgEFBQcDATAdBgNVHQ4EFgQU
M+vFYNfa4dECx6xE9OM+nnLULYswHwYDVR0jBBgwFoAUR56KmXklLQoXJ9FqKWtd
K9QV/w0wDQYJKoZIhvcNAQELBQADggEBAFxQ244Dkf19ohfshz2JXKZp991ZxLqS
jJO2yD7/j/MC/HdlnTRpebkRSOj0FHS3T9mV3ScmtunaS0jj6tH8GGd/OF7DlY52
gUd5MqRkokbOOXYJCJAy85ajyuR5DfghMYJ9EsOl73GmnGg+iEvpmpA4hwOaWA8b
9rzDD/XoLf+XUoFv15NY3dyHVZKvI8SpLSBuQUXZNkNmNu6ktJxd03/sJzlQ2S5Q
mU9GfB9L2k+ip66zBRB4CC06C05/HOEOonispyKmPx0NnQnHeTUin/JC5FIWVV22
tR3kPmbcEvSI0v1J46S55ZH0ksmPzczSzzj5TRu5/xhal4g2fhcgW+Q=
-----END CERTIFICATE-----
|}

let expired_pem = {|Certificate:
    Data:
        Version: 3 (0x2)
        Serial Number: 8192 (0x2000)
        Signature Algorithm: sha256WithRSAEncryption
        Issuer: CN=tls3-ca
        Validity
            Not Before: Jan  1 00:00:00 2020 GMT
            Not After : Jan  1 00:00:00 2021 GMT
        Subject: CN=leaf
        Subject Public Key Info:
            Public Key Algorithm: rsaEncryption
                Public-Key: (2048 bit)
                Modulus:
                    00:8c:e3:45:ba:de:f9:83:fe:98:21:84:3e:85:d0:
                    8a:c2:13:31:96:eb:43:6a:5d:0f:f5:fb:a9:97:3b:
                    a7:41:3f:98:98:97:df:85:97:76:17:06:6f:a7:f9:
                    3f:a2:cf:56:33:98:21:6a:a6:11:54:5f:80:30:d8:
                    03:11:23:9b:03:9f:1c:7e:7a:b1:16:aa:13:86:09:
                    08:da:a2:3e:3f:f1:a1:58:4a:7d:f5:66:c8:23:96:
                    84:e9:a3:65:0f:b9:a5:52:c0:c5:20:60:34:ff:71:
                    a6:2f:54:ad:76:94:c3:65:0d:b1:5f:58:ab:ff:cb:
                    ed:9f:f7:52:72:1e:8d:d0:c9:c1:8c:92:3b:ce:ee:
                    97:63:85:d4:d7:80:2f:84:74:4b:b7:cc:27:3c:14:
                    89:d0:31:f0:df:9d:91:fe:8f:3c:08:b1:9a:7c:40:
                    c7:13:70:bc:bd:d6:dc:97:e3:fc:9c:8c:37:d5:20:
                    e3:3f:f8:68:ef:45:1b:cc:18:07:fe:87:b1:87:27:
                    04:21:d6:0d:57:6d:23:4c:01:66:52:65:4a:aa:76:
                    51:01:4d:e1:81:c6:98:92:90:19:66:be:1a:71:f3:
                    41:53:78:05:78:71:0f:27:b4:8e:5e:30:60:b1:59:
                    60:f1:26:ff:6f:cc:b0:ce:29:d4:f2:96:67:be:62:
                    1d:f1
                Exponent: 65537 (0x10001)
        X509v3 extensions:
            X509v3 Subject Alternative Name: 
                DNS:example.com
            X509v3 Extended Key Usage: 
                TLS Web Server Authentication
            X509v3 Subject Key Identifier: 
                29:E1:2C:73:67:A2:8E:81:4E:9A:CF:27:3E:D1:D7:4B:D3:84:8E:C3
            X509v3 Authority Key Identifier: 
                95:90:E8:86:CF:8B:D6:0B:15:9D:A4:32:1F:6F:A4:74:A9:D0:7B:54
    Signature Algorithm: sha256WithRSAEncryption
    Signature Value:
        5a:a0:43:b7:c0:91:f1:74:b7:f4:80:b4:9c:8e:dc:6b:cd:1c:
        f0:a1:1d:bf:28:2f:85:b3:fa:e7:99:00:8d:7c:58:c7:da:99:
        91:fb:6c:d0:9e:4e:25:69:f6:80:31:c4:99:b7:40:9d:28:a7:
        8f:ac:a4:84:bd:14:ab:6d:6d:17:cc:4d:f3:c8:10:33:72:19:
        e4:ba:05:c3:40:b7:5a:4c:b8:95:fd:8f:90:56:78:f6:87:39:
        c6:1a:30:a1:87:ad:12:2a:96:ff:3a:49:cf:2b:67:38:40:dc:
        ed:62:b9:24:3e:46:f3:3d:8f:2d:13:3c:ba:75:57:a8:35:9c:
        63:a3:d8:3e:49:ee:f6:df:64:91:05:97:32:04:8e:65:b0:2e:
        e0:98:01:31:98:2c:49:a8:91:6c:40:ce:32:f4:d8:b5:fc:aa:
        ea:3c:38:2f:5f:ec:87:b0:94:38:e8:6a:8c:fd:ca:c9:08:c1:
        0f:2d:56:52:0d:c3:95:57:fd:96:b6:26:b8:d0:c7:ab:65:63:
        3e:0a:8f:b9:66:bf:14:fb:6e:83:aa:a6:de:60:e6:22:7d:a5:
        79:b4:b5:89:d0:20:68:10:fe:94:74:2c:52:9e:ba:5a:e1:4e:
        39:34:5a:42:4d:c5:8f:28:63:a0:79:ed:22:37:0a:d5:62:d1:
        91:9a:9d:7f
-----BEGIN CERTIFICATE-----
MIIDDDCCAfSgAwIBAgICIAAwDQYJKoZIhvcNAQELBQAwEjEQMA4GA1UEAwwHdGxz
My1jYTAeFw0yMDAxMDEwMDAwMDBaFw0yMTAxMDEwMDAwMDBaMA8xDTALBgNVBAMM
BGxlYWYwggEiMA0GCSqGSIb3DQEBAQUAA4IBDwAwggEKAoIBAQCM40W63vmD/pgh
hD6F0IrCEzGW60NqXQ/1+6mXO6dBP5iYl9+Fl3YXBm+n+T+iz1YzmCFqphFUX4Aw
2AMRI5sDnxx+erEWqhOGCQjaoj4/8aFYSn31ZsgjloTpo2UPuaVSwMUgYDT/caYv
VK12lMNlDbFfWKv/y+2f91JyHo3QycGMkjvO7pdjhdTXgC+EdEu3zCc8FInQMfDf
nZH+jzwIsZp8QMcTcLy91tyX4/ycjDfVIOM/+GjvRRvMGAf+h7GHJwQh1g1XbSNM
AWZSZUqqdlEBTeGBxpiSkBlmvhpx80FTeAV4cQ8ntI5eMGCxWWDxJv9vzLDOKdTy
lme+Yh3xAgMBAAGjbzBtMBYGA1UdEQQPMA2CC2V4YW1wbGUuY29tMBMGA1UdJQQM
MAoGCCsGAQUFBwMBMB0GA1UdDgQWBBQp4SxzZ6KOgU6azyc+0ddL04SOwzAfBgNV
HSMEGDAWgBSVkOiGz4vWCxWdpDIfb6R0qdB7VDANBgkqhkiG9w0BAQsFAAOCAQEA
WqBDt8CR8XS39IC0nI7ca80c8KEdvygvhbP655kAjXxYx9qZkfts0J5OJWn2gDHE
mbdAnSinj6ykhL0Uq21tF8xN88gQM3IZ5LoFw0C3Wky4lf2PkFZ49oc5xhowoYet
EiqW/zpJzytnOEDc7WK5JD5G8z2PLRM8unVXqDWcY6PYPknu9t9kkQWXMgSOZbAu
4JgBMZgsSaiRbEDOMvTYtfyq6jw4L1/sh7CUOOhqjP3KyQjBDy1WUg3DlVf9lrYm
uNDHq2VjPgqPuWa/FPtug6qm3mDmIn2lebS1idAgaBD+lHQsUp66WuFOOTRaQk3F
jyhjoHntIjcK1WLRkZqdfw==
-----END CERTIFICATE-----
|}

let expca_pem = {|Certificate:
    Data:
        Version: 3 (0x2)
        Serial Number: 12288 (0x3000)
        Signature Algorithm: sha256WithRSAEncryption
        Issuer: CN=exp-ca
        Validity
            Not Before: Jan  1 00:00:00 2020 GMT
            Not After : Jan  1 00:00:00 2021 GMT
        Subject: CN=exp-ca
        Subject Public Key Info:
            Public Key Algorithm: rsaEncryption
                Public-Key: (2048 bit)
                Modulus:
                    00:b8:cf:02:02:6c:d2:bd:94:69:41:14:59:e4:07:
                    e4:4d:be:9d:75:6e:59:3f:54:a3:3c:ae:d2:5d:5b:
                    62:ee:36:02:92:9e:74:ec:e5:4a:74:44:34:ce:4d:
                    82:86:37:33:30:84:7b:6d:ad:53:55:3b:5f:52:30:
                    f4:e2:5c:0d:eb:4b:bf:1e:77:59:7c:5a:d4:4c:30:
                    0c:fb:b8:0c:24:08:bf:06:3b:b9:c6:74:81:db:85:
                    4b:e7:1a:04:34:56:ed:e2:6f:f8:dd:57:d5:2d:9b:
                    e0:e3:95:cc:a2:7f:e1:38:cf:b5:14:38:53:9b:85:
                    cf:03:7d:cb:69:58:87:92:8e:bf:cf:62:37:45:e2:
                    5b:22:b1:c4:64:4a:cc:91:0b:5d:fa:ad:28:d2:95:
                    73:e3:7b:23:0e:ba:c6:d2:0e:d6:a5:cd:f5:da:82:
                    91:08:9a:6d:0a:21:18:01:28:88:b6:21:0c:e7:1c:
                    84:ad:f2:a8:9c:20:03:dd:6e:71:14:90:ed:c8:d2:
                    8a:01:17:7a:21:86:35:ea:38:e5:c2:5d:db:29:45:
                    7e:f5:52:a3:57:34:0d:17:ac:4a:7f:fd:50:33:4a:
                    ca:d4:fa:b7:86:c3:e5:2e:e2:50:62:7e:3e:3d:1b:
                    b2:30:65:00:9d:5b:ee:3f:d3:5c:01:eb:9b:4d:ad:
                    a4:33
                Exponent: 65537 (0x10001)
        X509v3 extensions:
            X509v3 Basic Constraints: critical
                CA:TRUE
            X509v3 Key Usage: critical
                Certificate Sign
            X509v3 Subject Key Identifier: 
                73:20:A0:F7:CB:AB:B9:1F:3E:FA:8A:28:C0:3B:88:DE:72:53:25:24
    Signature Algorithm: sha256WithRSAEncryption
    Signature Value:
        0d:43:35:30:69:e6:50:ec:7e:4a:7d:e5:59:38:44:94:9a:fe:
        78:41:37:9f:7a:c0:60:12:c5:4c:36:2b:95:11:d9:fc:7a:74:
        c0:68:a3:5f:21:ed:48:6f:45:fc:a8:1d:86:59:46:a4:a9:ef:
        ee:b5:8c:83:4f:38:b7:fe:ce:4d:bc:9f:34:73:54:30:45:f8:
        6e:84:c0:b7:72:5c:5e:bc:eb:de:3c:d3:6d:55:b3:0f:05:b5:
        b7:1f:b6:47:b2:f6:8d:6a:3e:e9:a5:78:97:88:8d:c7:1e:51:
        ca:27:90:02:83:06:31:df:59:4b:29:55:c1:49:33:3d:aa:7f:
        a8:c8:29:b8:7f:eb:47:91:42:14:94:e3:38:a0:95:3b:29:40:
        f7:d9:89:55:b0:b8:3a:07:38:11:b0:f4:05:a4:d3:15:b8:e9:
        f6:39:8a:ab:4d:af:e0:81:1e:fc:32:ca:fe:76:6b:c4:a0:75:
        30:07:74:66:34:5c:e9:57:2b:eb:79:6f:e7:b3:2e:5e:70:1f:
        8f:b4:bc:7e:b3:0c:69:4a:e3:a1:f9:c3:3d:0b:c5:6e:90:f5:
        48:66:b9:52:86:db:2e:6b:c4:0a:95:b8:22:9a:7b:bb:50:7d:
        a2:db:d6:ae:13:92:70:1f:26:89:f6:16:dc:73:2a:0b:24:a7:
        c6:75:c9:8d
-----BEGIN CERTIFICATE-----
MIIC4DCCAcigAwIBAgICMAAwDQYJKoZIhvcNAQELBQAwETEPMA0GA1UEAwwGZXhw
LWNhMB4XDTIwMDEwMTAwMDAwMFoXDTIxMDEwMTAwMDAwMFowETEPMA0GA1UEAwwG
ZXhwLWNhMIIBIjANBgkqhkiG9w0BAQEFAAOCAQ8AMIIBCgKCAQEAuM8CAmzSvZRp
QRRZ5AfkTb6ddW5ZP1SjPK7SXVti7jYCkp507OVKdEQ0zk2ChjczMIR7ba1TVTtf
UjD04lwN60u/HndZfFrUTDAM+7gMJAi/Bju5xnSB24VL5xoENFbt4m/43VfVLZvg
45XMon/hOM+1FDhTm4XPA33LaViHko6/z2I3ReJbIrHEZErMkQtd+q0o0pVz43sj
DrrG0g7Wpc312oKRCJptCiEYASiItiEM5xyErfKonCAD3W5xFJDtyNKKARd6IYY1
6jjlwl3bKUV+9VKjVzQNF6xKf/1QM0rK1Pq3hsPlLuJQYn4+PRuyMGUAnVvuP9Nc
AeubTa2kMwIDAQABo0IwQDAPBgNVHRMBAf8EBTADAQH/MA4GA1UdDwEB/wQEAwIC
BDAdBgNVHQ4EFgQUcyCg98uruR8++ooowDuI3nJTJSQwDQYJKoZIhvcNAQELBQAD
ggEBAA1DNTBp5lDsfkp95Vk4RJSa/nhBN596wGASxUw2K5UR2fx6dMBoo18h7Uhv
RfyoHYZZRqSp7+61jINPOLf+zk28nzRzVDBF+G6EwLdyXF686948021Vsw8Ftbcf
tkey9o1qPumleJeIjcceUconkAKDBjHfWUspVcFJMz2qf6jIKbh/60eRQhSU4zig
lTspQPfZiVWwuDoHOBGw9AWk0xW46fY5iqtNr+CBHvwyyv52a8SgdTAHdGY0XOlX
K+t5b+ezLl5wH4+0vH6zDGlK46H5wz0LxW6Q9UhmuVKG2y5rxAqVuCKae7tQfaLb
1q4TknAfJon2FtxzKgskp8Z1yY0=
-----END CERTIFICATE-----
|}

let expleaf_pem = {|-----BEGIN CERTIFICATE-----
MIIDHzCCAgegAwIBAgIUVfcvSgX0fO8sSFcnrATU5Kv19RcwDQYJKoZIhvcNAQEL
BQAwETEPMA0GA1UEAwwGZXhwLWNhMCAXDTI2MTIxODAwMTk1MloYDzIxMjYxMTI0
MDAxOTUyWjAPMQ0wCwYDVQQDDARsZWFmMIIBIjANBgkqhkiG9w0BAQEFAAOCAQ8A
MIIBCgKCAQEAnTNA14Rq4EJjy6SqJoXSSYx++Tul9UTjtZI7xS/NgUKYw/yJslRp
175FGvzT6MzoxD9smf9pUJhTDhI+/DFSXXFD3R5tAdguKpg2SEra/SGqnsCt4tnv
mTh8LJbBTPFWHsLscpZltULCV17KwbXnLLUkhzerhG2hcScitbLuugUT02zl/sOH
5B1VIOk90Z5PqOWQ7lKhFL8e3X2I1yQhT1CyJLGjgkdvSBQHKJQ8GvfjwSGYHPgA
hrEmKCczB4/FmL/IaZFlWKPTsLer2a+PygyS/Zhg1ws5TKRC7soEKMNHctNXaZcF
fEKReXq3au0NFjpzqGUuajIYhObG14juywIDAQABo28wbTAWBgNVHREEDzANggtl
eGFtcGxlLmNvbTATBgNVHSUEDDAKBggrBgEFBQcDATAdBgNVHQ4EFgQU9ZcO7L7U
H4jBOryQnVbQLwre0l8wHwYDVR0jBBgwFoAUcyCg98uruR8++ooowDuI3nJTJSQw
DQYJKoZIhvcNAQELBQADggEBALUkG9ZZ+RFDrdxUMqXCeVe9eimnt0M59vz69wwL
veFI45KtVpKg8hgsWN6tPbqIapZLhXNggrQScFdqKp/IxPsV0rXvp9KmRvmK+FU2
dygmJ4Aa2lgDgdwCVR5apeqC/+52GYEbFSAb3fvM3Lo37ToCEhzHfPHVfOGhfV70
CWDyHAsEqQONHtwz90XxHkhFegrVzQY/ZlLJ9ANVKhMHSmgSZV2OFoUz5+jj1OBW
GvOdb6eZP6unNpOYkknMyiLCO/zZGwVzFAzvZXLfLY5kGnFofPCakHk4aggROKcd
1mDsacf9tJgFoq/cGjmvKA0PKMtvzxIw3IVWQveXdwaQ9ms=
-----END CERTIFICATE-----
|}


let () =
  let v6 = [ der v6_pem ] in
  (* IPv6 SAN: compressed, expanded, uppercase, zone, brackets *)
  ok "v6 ::1" ca_pem "::1" v6;
  ok "v6 expanded" ca_pem "2001:0db8:0000:0000:0000:0000:0000:0001" v6;
  ok "v6 upper" ca_pem "2001:DB8::1" v6;
  ok "v6 brackets" ca_pem "[::1]" v6;
  ok "v6 zone" ca_pem "::1%lo" v6;
  bad "v6 other" ca_pem "::2" v6;
  bad "v6 mapped not v4" ca_pem "::ffff:127.0.0.1" v6;
  bad "v6 malformed" ca_pem "2001:::1" v6;
  bad "v6 too many" ca_pem "1:2:3:4:5:6:7:8:9" v6;
  ok "v4" ca_pem "127.0.0.1" v6;
  bad "v4 leading zero" ca_pem "0127.0.0.1" v6;
  bad "v4 hex" ca_pem "0x7f.0.0.1" v6;
  (* DNS: case, trailing dot, wildcard *)
  ok "dns" ca_pem "example.com" v6;
  ok "dns case+dot" ca_pem "EXAMPLE.com." v6;
  ok "wildcard" ca_pem "foo.example.com" v6;
  bad "wildcard two labels" ca_pem "a.b.example.com" v6;
  bad "empty label" ca_pem ".example.com" v6;
  bad "cn no fallback" ca_pem "leaf" v6;
  ok "san trailing dot" ca_pem "example.com" [ der trail_pem ];
  (* wildcard needs >= 3 labels (Bun) *)
  bad "star com" ca_pem "example.com" [ der wild2_pem ];
  bad "star localhost" ca_pem "foo.localhost" [ der wild2_pem ];
  (* partial wildcard leftmost (Bun) *)
  ok "partial f*" ca_pem "foo.example.com" [ der partial_pem ];
  ok "partial f" ca_pem "f.example.com" [ der partial_pem ];
  bad "partial miss" ca_pem "bar.example.com" [ der partial_pem ];
  (* IDN host -> punycode SAN *)
  ok "idn" ca_pem "m\xc3\xbcnchen.de" [ der idn_pem ];
  ok "idn sub" ca_pem "foo.m\xc3\xbcnchen.de" [ der idn_pem ];
  ok "punycode" ca_pem "xn--mnchen-3ya.de" [ der idn_pem ];
  (* chain details *)
  bad "leaf KU no digitalSignature" ca_pem "example.com" [ der noku_pem ];
  bad "unknown critical ext" ca_pem "example.com" [ der crit_pem ];
  bad "expired leaf" ca_pem "example.com" [ der expired_pem ];
  bad "expired anchor" expca_pem "example.com" [ der expleaf_pem ];
  bad "NC excluded dns" ca_pem "example.com"
    [ der nc_leaf_pem; der nc_pem ];
  bad "NC permitted ip miss" ca_pem "example.com"
    [ der ncip_leaf_pem; der ncip_pem ];
  bad "intermediate KU no keyCertSign" ca_pem "example.com"
    [ der nokuca_leaf_pem; der nokuca_pem ];
  (* unused extra presented cert (expired) must not break path *)
  ok "extra presented ignored" ca_pem "example.com"
    [ der v6_pem; der expired_pem ];
  (* system CA bundle must still parse under the stricter
     extension rules: failure must be chain, not bundle *)
  (match
     Bear_tls_server.verify_server_chain ~anchors_pem:None
       ~host:"example.com" v6
   with
   | Error e ->
       let contains sub =
         let ls = String.length sub and le = String.length e in
         let rec go i =
           i + ls <= le && (String.sub e i ls = sub || go (i + 1))
         in
         go 0
       in
       if not (contains "chain verification failed") then
         failwith ("tls3: system bundle: " ^ e)
   | Ok () -> failwith "tls3: test CA leaf in system bundle?");
  print_endline "test_tls3 ok"
