# GigaLean for Lean 4

A Lake library for explicit GigaLean searches, local goal inspection, goal-driven lemma retrieval, deterministic Lean → English translation, and statement-specification alignment audits. Targets **Lean 4.37.1** with zero external Lean dependencies. Run `lake build && lake env lean Test.lean` in this repository for offline tests. To use it in your own project, add this dependency to `lakefile.toml` and run `lake update GigaLean`.

```toml
[[require]]
name = "GigaLean"
git = "https://github.com/ricfulop/gigalean-lean4.git"
rev = "v1.1.0"
```

```lean
import GigaLean
#gl_search "Nat.add_comm"
#gl_type "|- _ + _ = _ + _"
#gl_paper "2501.03234"
#gl_missing "FourColor"
#gl_translate "theorem add_zero (n : Nat) : n + 0 = n := Nat.add_zero n"
#gl_spec_audit "theorem sub_add (n : Nat) : n - 1 + 1 = n := by sorry"
#gl_spec_audit "theorem sub_add (n : Nat) : n - 1 + 1 = n := by sorry" "For all integers n, (n - 1) + 1 = n."

example (a b : Nat) : a + b = b + a := by
  gl_goal         -- offline: display current goal target
  gl_search_goal  -- opt-in network: query GigaLean for `|- <goal>`, ranking local env, Mathlib/CSLib core & T0 first
  exact Nat.add_comm a b
```

Network requests are disabled by default. In a trusted project review your queries before enabling the process with `GIGALEAN_ALLOW_SEARCH=1 lake env lean Live.lean`. Declaration searches (`#gl_search`, `#gl_type`, `gl_search_goal`) default to `exclude_private=true`, `prefer_mathlib=true`, `prefer_cslib=auto` (auto-promoted when `lake-manifest.json` references `cslib`), `sorry_free=true`, `include_compiled=true`, `deduplicate=true`, and `include_upstream=false`, and surface `Mathlib/Core` / `CSLib` badges, `✓ T0` cryptographic kernel-verification badges, toolchain mismatch warnings, and compiled `.olean` elaborated types.

Optional environment variables:
- `GIGALEAN_URL` — HTTPS API root or loopback HTTP with a port (default `https://api.gigalean.org`)
- `GIGALEAN_PIN_LEAN_VERSION=1` (or `GIGALEAN_LEAN_VERSION=4.37.1`) — filter results to the current Lean toolchain version
- `GIGALEAN_SORRY_FREE=0` — include declarations containing `sorry` (`sorry_free=true` by default)
- `GIGALEAN_T0_ONLY=1` — restrict results to T0 cryptographically kernel-verified declarations
- `GIGALEAN_PREFER_CSLIB=true|false|auto` — override automatic `lake-manifest.json` CSLib detection
- `GIGALEAN_INCLUDE_COMPILED=0` / `GIGALEAN_DEDUPLICATE=0` — disable compiled `.olean` types or canonical dedup
- `GIGALEAN_KEY` — optional `glk_...` researcher/write API key sent via `X-GigaLean-Key`

Remove network commands from checked-in proofs to keep builds offline. A local name match establishes availability only; Lean's kernel checks the actual proof.

[Explore GigaLean](https://gigalean.org) · [GigaLean Code for VS Code, Cursor and VSCodium](https://github.com/ricfulop/gigalean-vscode)
