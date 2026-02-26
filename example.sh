#!/bin/sh

bname=hs-fileinfo-asn1
bin=$(cabal exec -- which "${bname}")

sample=$(cabal exec -- which "hs-fileinfo-asn1-sample")

ider="./sample.d/input.asn1.der.dat"

der2json(){
	cat /dev/stdin |
		python3 -c 'import asn1tools; import sys; import json; import functools; functools.reduce(
            lambda state, f: f(state),
            [
                functools.partial(
                    asn1tools.compile_files("./fileinfo.asn").decode,
                    "FileInfo",
                ),
                json.dumps,
                print,
            ],
            sys.stdin.buffer.read(),
        )' |
        jq
}

geninput(){
	mkdir -p sample.d
	./hs-fileinfo-asn1-sample > "${ider}"
}

ln -sf "${bin}" ./
ln -sf "${sample}" ./

test -f "${ider}" || geninput

cat "${ider}" | "${bin}"
