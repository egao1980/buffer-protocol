# buffer-protocol

Typed, sliceable buffers and bulk copies for [cl-stack](https://github.com/egao1980/cl-stack): one model for octets and numeric columns whether they live in the Lisp heap, in `static-vectors` memory, or in foreign memory owned by a C library. Design and survey: [docs/research/zero-copy-buffers.md](https://github.com/egao1980/cl-stack/blob/main/docs/research/zero-copy-buffers.md) ([arrow-protocol#8](https://github.com/egao1980/arrow-protocol/issues/8)).

```lisp
(asdf:load-system "buffer-protocol")

;; bulk copies: one memcpy (a per-element loop only where a Lisp boxes the type)
(stack-buffer:foreign-to-vector ptr n :element-type :f64)   ; → (simple-array double-float (n))
(stack-buffer:vector-to-foreign vector ptr)

;; accumulate octets without VECTOR-PUSH-EXTEND per byte
(stack-buffer:read-stream-octets stream :max (* 64 1024 1024))  ; more: buffer-limit-exceeded
(stack-buffer:read-stream-octets stream :max 4096 :on-max :truncate) ; → first 4096 octets, cut-p
(let ((b (stack-buffer:make-octet-builder)))
  (stack-buffer:builder-append b chunk :start 0 :end n)
  (stack-buffer:builder-append-foreign b ptr n)
  (stack-buffer:builder-octets b))

;; buffers: :lisp / :static / :foreign, zero-copy slices, scoped release
(stack-buffer:with-buffer (col (stack-buffer:wrap-foreign ptr n :element-type :i64
                                  :release (lambda () (arrow-release …)) :read-only t))
  (stack-buffer:with-buffer (tail (stack-buffer:buffer-slice col 1000))
    (stack-buffer:buffer-ref tail 0)))
```

| | |
|--|--|
| element types | `:u8 :i8 :u16 :i16 :u32 :i32 :u64 :i64 :f32 :f64` (Arrow / C names) |
| `make-buffer n &key element-type kind initial-element read-only` | `:lisp` (GC), `:static` (static-vectors: `aref`-able, stable address), `:foreign` (`foreign-alloc`) |
| `wrap-vector v &key start end` / `wrap-foreign ptr n &key release owner` | views over existing storage, no copy; `wrap-vector` checks `0 <= start <= end <= (length v)` (`buffer-bounds-error`) and that `:element-type` has the vector's element size (`type-error`); `wrap-foreign` needs `n >= 0` (0.3.3, #11); `release` runs with the last reference; `:owner buf` shares `buf`'s owner instead (many views of one foreign allocation, e.g. an imported Arrow array, freed once) |
| `make-buffer … :kind :foreign :alignment 64 :initialize nil` | aligned foreign memory, optionally left uninitialized for a bulk copy |
| `make-buffer … :kind :static :alignment 64` | aligned static vector where `static-alignment-supported-p`, else `buffer-alignment-unsupported` (below) |
| `buffer-reference-count` | references still held on a buffer's owner |
| `buffer-slice b start end` | a view sharing storage and owner (retains it) |
| `retain` / `release` / `with-buffer` | one reference per header; the last release frees `:static` / `:foreign` storage |
| `buffer-ref` / `(setf buffer-ref)`, `buffer-vector` | element access; the raw Lisp vector of `:lisp` / `:static` buffers (`buffer-released-error` once released, read-only from 0.3.3, #12; offset in `buffer-offset`; `nil` for an ABCL `:static` buffer that is foreign memory, see below) |
| `buffer-to-vector`, `buffer-copy b &key kind` | one bulk copy out |
| `read-stream-octets stream &key max on-max chunk` | the rest of a binary stream. Over `:max`: `:on-max :error` (default) signals `buffer-limit-exceeded`; `:truncate` (0.6.0, #16) returns the first `:max` octets and `t`, and takes at most one more octet from the stream |
| `buffer-pointer` (`:static` / `:foreign`), `with-buffer-pointer` | a foreign pointer; `:lisp` buffers are pinned for the body only (never block in it) |
| conditions | `buffer-released-error`, `buffer-read-only-error`, `buffer-bounds-error`, `buffer-limit-exceeded`, `buffer-alignment-unsupported` (restart `use-default-alignment`); warning `buffer-leaked` (the finalizer backstop freed an unreleased owner) |

**Alignment.** `:alignment` is a power of two (else a `type-error`). `:foreign` meets any alignment. `:static` goes through static-vectors, which aligns only on SBCL on Unix:
- SBCL on Linux and macOS: up to 4096 (below 16 you get 16).
- SBCL on Windows, CCL, ECL, ABCL and the rest: none.
- Without `:alignment` nothing changes: static-vectors' default (16 on SBCL).

Where it can't be met, `make-buffer` signals `buffer-alignment-unsupported` (a `buffer-error`; readers `-alignment`, `-kind`) instead of handing back a less aligned buffer. Restart `use-default-alignment` allocates anyway; `static-alignment-supported-p n` asks first. `:lisp` buffers have no stable address and ignore `:alignment`.

**Lifetime rule:** release what you create or slice (`with-buffer`). The finalizer only catches leaks; GC timing knows nothing about foreign memory.

**Implementations:** SBCL, CCL, ECL as specialized vectors. ABCL stores floats and 64-bit integers boxed in Lisp arrays, so its copies fall back to per-element loops; its zero-copy route (FFM `MemorySegment` / direct `ByteBuffer`) is planned, see the research doc. ABCL details:
- `:static` is a static vector for `:u8 :u16 :u32` only (static-vectors makes nio buffers over JNA memory for those). Other element types get foreign memory: same stable address, release, `buffer-ref` and `buffer-pointer`, but `buffer-vector` is `nil`. `(static-vector-element-type-p type)` says which (#4).
- A 0-length `:static` buffer is an empty Lisp vector with a 1-byte foreign allocation behind `buffer-pointer` (JNA has no 0-byte `Memory`, #9). Same as elsewhere: length 0, non-null pointer, freed on release.
- `with-buffer-pointer` on a `:lisp` buffer hands out a pointer to a foreign copy, written back after the body (Java arrays have no address). Bulk copies use one memcpy for `:u8` only: cffi-abcl reads `(unsigned-byte 16 / 32)` back through a signed view.
- Needs trivial-features 1.0.1 or later in the lock (`:64-bit` on a 64-bit JVM; 1.0 made CFFI's `:size` 4 bytes there, so `memcpy` got a cut length). Its asd has no `:version`, so the dependency cannot say so.

Used by arrow-protocol's C Data Interface (`arrow-protocol/c-data`).

## Without cffi: `buffer-protocol/octets`

The octet builder (all but `builder-append-foreign`), `read-stream-octets`, the
in-memory octet streams and the conditions are plain Lisp. A library that needs
only those depends on `"buffer-protocol/octets"` (0.7.0, #22), which loads
trivial-gray-streams and nothing else. The package is the same; `buffer-protocol`
builds on it.

## In-memory octet streams

Use ordinary binary stream operations to read from an octet vector or collect
output in memory (0.4.0).

```lisp
(let ((bytes (stack-buffer:with-output-to-octets (out)
               (write-byte 255 out)
               (write-sequence #(0 17 42) out))))
  (stack-buffer:with-input-from-octets (in bytes :start 1 :end 3)
    (stack-buffer:read-stream-octets in)))  ; → #(0 17)
```

`make-octet-input-stream` borrows a vector of `(unsigned-byte 8)`. Changes to
unread bytes are visible through the stream. The range includes `:start`
(default 0) and excludes `:end` (default the vector length). An empty range
is valid. Reversed or out-of-range indices signal `buffer-bounds-error`.

`make-octet-output-stream` collects bytes until `get-output-stream-octets`
returns them as a simple octet vector and empties the stream. You can keep
writing to the stream without changing earlier results.

The classes `octet-input-stream` and `octet-output-stream` are exported for
type dispatch (0.5.0): specialize your own methods on them, for example a bulk
read on the input stream, which never waits.

Both macros close their stream on every exit. `with-input-from-octets`
returns all values of its body. `with-output-to-octets` returns the collected
octets on normal exit.

## License

MIT
