# toml-protocol

CLOS TOML encode/decode for [cl-stack](https://github.com/egao1980/cl-stack). Same shape as `json-protocol`.

| System | Role |
|--------|------|
| `toml-protocol` | Generics, conditions, `encode` / `decode`, serdes `:toml` |
| `toml-backend-tomlet` | **Default** — [Tomlet 0.1.3](https://github.com/egao1980/tomlet) or later for decoding, including negative exponents, nested arrays of tables and supplementary Unicode escapes on ABCL. The emitter lives here. |

Nick `stack-toml`. Load the backend so `*toml-backend*` is bound.

```lisp
(asdf:load-system "toml-backend-tomlet")
(toml-protocol:decode "host = \"localhost\"")
(stack-toml:encode ht)
```

Lisp mapping: tables → `equal` string-key hash-tables; arrays → vectors; booleans `t`/`nil`; offset date-time → `datetime-protocol` `zoned-moment`; local date/time → `date` / `moment` / `time-of-day`. No JSON null — omit keys.

## Decode limits

`decode` / `decode-octets` check the text before the backend parses it (one pass, no recursion). Past a limit: `toml-parse-limit-error` (a `toml-parse-error` and a `toml-limit-error`; readers `toml-limit-error-limit`, `toml-limit-error-value`), with a `use-value` restart whose value `decode` returns.

| Option | Special | Default |
|--------|---------|---------|
| `:max-depth` | `*toml-max-depth*` | 512 (tables + arrays; root = 1) |
| `:max-key-segments` | `*toml-max-key-segments*` | 128 (`a.b.c` = 3) |
| `:max-number-length` | `*toml-max-number-length*` | 4300 (bare value token) |
| `:max-input-length` | `*toml-max-input-length*` | `nil` (none) |

`nil` turns a limit off. Other failures are `toml-parse-error`; `toml-error-cause` holds the backend condition.

```lisp
(handler-bind ((toml-protocol:toml-parse-limit-error
                 (lambda (c) (use-value (make-hash-table :test #'equal) c))))
  (toml-protocol:decode untrusted-text))
```

## Tests

`tests/fixtures/toml-test/`: the TOML 1.0.0 cases of the official [toml-test](https://github.com/toml-lang/toml-test) suite (v2.2.0), frozen by its `generate.sh`. Valid cases must decode and round-trip through `encode`; invalid ones must signal `toml-parse-error`.

## License

MIT — see [LICENSE](LICENSE).
