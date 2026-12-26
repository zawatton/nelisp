short "/:/a//b"
embedded-user "/prefix/~no-such-cxspeed3-user/suffix"
embedded-home "~/suffix"
embedded-double "/tail"
long "/one/two/three/four/~missing-cxspeed3/x"
multibyte "/資料"
environment-shadow "/b/suffix"
unknown-environment "$CXSPEED3_UNSET/x"
error (wrong-type-argument stringp nil)
error (wrong-type-argument stringp 7)
error (wrong-type-argument stringp [])
