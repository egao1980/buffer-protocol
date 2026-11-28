# buffer-protocol

Typed, sliceable buffers and bulk copies for [cl-stack](https://github.com/egao1980/cl-stack): one model for octets and numeric columns whether they live in the Lisp heap, in `static-vectors` memory, or in foreign memory owned by a C library. Design and survey: [docs/research/zero-copy-buffers.md](https://github.com/egao1980/cl-stack/blob/main/docs/research/zero-copy-buffers.md) ([arrow-protocol#8](https://github.com/egao1980/arrow-protocol/issues/8)).

```lisp
(asdf:load-system "buffer-protocol")

;; bulk copies: one memcpy (a per-element loop only where a Lisp boxes the type)
(stack-buffer:foreign-to-vector ptr n :element-type :f64)   ; → (simple-array double-float (n))
(stack-buffer:vector-to-foreign vector ptr)

;; accumulate octets without VECTOR-PUSH-EXTEND per byte
(stack-buffer:read-stream-octets stream :max (* 64 1024 1024))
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
| `wrap-vector v &key start end` / `wrap-foreign ptr n &key release owner` | views over existing storage, no copy; `release` runs with the last reference; `:owner buf` shares `buf`'s owner instead (many views of one foreign allocation, e.g. an imported Arrow array, freed once) |
| `make-buffer … :kind :foreign :alignment 64 :initialize nil` | aligned foreign memory, optionally left uninitialized for a bulk copy |
| `buffer-reference-count` | references still held on a buffer's owner |
| `buffer-slice b start end` | a view sharing storage and owner (retains it) |
| `retain` / `release` / `with-buffer` | one reference per header; the last release frees `:static` / `:foreign` storage |
| `buffer-ref` / `(setf buffer-ref)`, `buffer-vector` | element access; the raw Lisp vector of `:lisp` / `:static` buffers (offset in `buffer-offset`) |
| `buffer-to-vector`, `buffer-copy b &key kind` | one bulk copy out |
| `buffer-pointer` (`:static` / `:foreign`), `with-buffer-pointer` | a foreign pointer; `:lisp` buffers are pinned for the body only (never block in it) |
| conditions | `buffer-released-error`, `buffer-read-only-error`, `buffer-bounds-error`, `buffer-limit-exceeded`; warning `buffer-leaked` (the finalizer backstop freed an unreleased owner) |

**Lifetime rule:** release what you create or slice (`with-buffer`). The finalizer only catches leaks; GC timing knows nothing about foreign memory.

**Implementations:** SBCL, CCL, ECL as specialized vectors. ABCL stores floats and 64-bit integers boxed in Lisp arrays, so its copies fall back to per-element loops; its zero-copy route (FFM `MemorySegment` / direct `ByteBuffer`) is planned, see the research doc.

Used by arrow-protocol's C Data Interface (`arrow-protocol/c-data`). Not yet: pooled buffers (http2's pool folds in later), I/O integration.

## License

MIT
