# cbor-protocol

CLOS **CBOR** encode/decode for [cl-stack](https://github.com/egao1980/cl-stack) (RFC 8949). Same Lisp mapping as [`json-protocol`](https://github.com/egao1980/json-protocol), plus byte strings and tags. Implements [`serdes-protocol`](https://github.com/egao1980/serdes-protocol) `:cbor`.

OCI **0.2.2** — `ghcr.io/egao1980/cl-systems/cbor-protocol:0.2.2`

```lisp
(asdf:load-system "cbor-protocol")   ; nick stack-cbor; registers :cbor

(stack-cbor:encode 42)                          ; octets
(serdes-protocol:encode ht :format :cbor)
(serdes-protocol:format-media-type :cbor)       ; "application/cbor"
```

| JSON | CBOR extra |
|------|------------|
| object → equal hash-table | byte string → `(vector (unsigned-byte 8))` |
| array → vector | tag → `cbor-tag` (2/3 become bignums) |
| null → `:null` · false → `nil` · true → `t` | indefinite lengths decoded, definite encoded |
| integer | past 64 bits: tags 2 / 3 both ways |
| float | half, single and double decoded, single and double encoded, with `-0.0`, infinities and NaN payloads; the same on SBCL, CCL and ABCL |

All of RFC 8949 appendix A decodes except the three unassigned simple values (`tests/fixtures/appendix-a.sexp`).

## Untrusted input

- `decode` refuses arrays, maps and tags nested deeper than `:max-depth` (default `*cbor-max-depth*`, 512; `nil`: no limit) with `cbor-parse-limit-error`. Its `use-value` restart puts a value in place of the too-deep item and goes on.
- A declared length or count is checked against the bytes left before anything is allocated.
- Text goes through encoding-protocol (0.2.2, #11): ABCL reads and writes characters past U+FFFF, and a string with no UTF-8 form (half a surrogate pair) is a `cbor-encode-error`.
- Every malformed input is a `cbor-parse-error`; for invalid UTF-8 `cbor-error-cause` holds the original condition.

```lisp
(handler-bind ((stack-cbor:cbor-parse-limit-error
                 (lambda (c) (use-value :too-deep c))))
  (stack-cbor:decode octets :max-depth 64))
```

## License

MIT — see [LICENSE](LICENSE).
