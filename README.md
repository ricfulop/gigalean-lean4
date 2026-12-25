# GigaLean for Lean 4

A Lake library for explicit GigaLean searches, local goal inspection, goal-driven lemma retrieval, and deterministic Lean → English translation. Lean 4.37.1, no external Lean dependencies. Run `lake build && lake env lean Test.lean` in this repository for offline tests. To use it in your own project, add this dependency to `lakefile.toml` and run `lake update GigaLean`.

```toml
[[require]]
name = "GigaLean"
git = "https://github.com/ricfulop/gigalean-lean4.git"
rev = "main"
```

```lean
import GigaLean
#gl_search "Nat.add_comm"
#gl_type "|- _ + _ = _ + _"
#gl_paper "2501.03234"
#gl_missing "FourColor"
#gl_translate "theorem add_zero (n : Nat) : n + 0 = n := Nat.add_zero n"

example (a b : Nat) : a + b = b + a := by
  gl_goal         -- offline: display current goal target
  gl_search_goal  -- opt-in network: query GigaLean for `|- <goal>`, ranking local env & Mathlib/Core first
  exact Nat.add_comm a b
```

Network requests are disabled by default. In a trusted project review your queries before enabling the process with `GIGALEAN_ALLOW_SEARCH=1 lake env lean Live.lean`. Declaration searches (`#gl_search`, `#gl_type`, `gl_search_goal`) default to `exclude_private=true`, `prefer_mathlib=true`, and `include_upstream=false`, and rank hits present in `(← getEnv)` and Mathlib/Lean core first.

Optional environment variables:
- `GIGALEAN_URL` — HTTPS API root or loopback HTTP with a port (default `https://api.gigalean.org`)
- `GIGALEAN_PIN_LEAN_VERSION=1` (or `GIGALEAN_LEAN_VERSION=4.36.0`) — filter results to the current Lean toolchain version
- `GIGALEAN_SORRY_FREE=1` — exclude declarations containing `sorry`
- `GIGALEAN_KEY` — optional `glk_...` researcher/write API key sent via `X-GigaLean-Key`

Remove network commands from checked-in proofs to keep builds offline. A local name match establishes availability only; Lean's kernel checks the actual proof.

[Explore GigaLean](https://gigalean.org) · [GigaLean Code for VS Code, Cursor and VSCodium](https://github.com/ricfulop/gigalean-vscode)
