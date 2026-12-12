# GigaLean for Lean 4

A Lake library for explicit GigaLean searches and local goal inspection. Lean 4.36, no external Lean dependencies. Run `lake build && lake env lean Test.lean` in this repository for offline tests. To use it in your own project, add this dependency to `lakefile.toml` and run `lake update GigaLean`.

```toml
[[require]]
name = "GigaLean"
git = "https://github.com/ricfulop/gigalean-lean4.git"
rev = "v1.0.0"
```

```lean
import GigaLean
#gl_search "Nat.add_comm"
#gl_type "|- _ + _ = _ + _"
#gl_paper "2501.03234"
#gl_missing "FourColor"
```

Network requests are disabled by default. In a trusted project review the string literals before enabling the process with `GIGALEAN_ALLOW_SEARCH=1 lake env lean Live.lean`. All search commands in that process can send queries. The client uses curl and disables forwarding to Loogle. Use GIGALEAN_URL for an HTTPS API root or loopback HTTP with a port. Remove the commands from checked-in proofs to keep builds offline.

The `gl_goal` tactic displays the current target locally. Use Lean's `exact?` to find an application. A local name match establishes availability only. Lean checks the actual proof. Metaprograms can call `GigaLean.search` or parse saved data with `GigaLean.decode`.

[Explore GigaLean](https://gigalean.org) · [GigaLean Code for VS Code, Cursor and VSCodium](https://github.com/ricfulop/gigalean-vscode)
