import GigaLean

example (a b : Nat) : a + b = b + a := by
  gl_goal
  exact Nat.add_comm a b

#guard (GigaLean.decode .paper "{\"papers\":[]}").toOption.map Array.size == some 0
#guard (GigaLean.decode .signature "{}").toOption.isNone

def sampleHitsJson : String :=
  "{\"hits\":[" ++
    "{\"name\":\"Ext.foo\",\"repo\":\"community/demo\",\"type_sig\":\"True\",\"url\":\"https://example.com/1\",\"is_mathlib_core\":false,\"sorry_free\":true,\"lean_toolchain\":\"leanprover/lean4:v4.36.0\"}," ++
    "{\"name\":\"Cslib.Automata.accepts\",\"repo\":\"leanprover/cslib\",\"type_sig\":\"True\",\"url\":\"https://example.com/cs\",\"is_cslib_core\":true,\"is_foundation_core\":true,\"t0_verified\":true,\"assurance_level\":\"T0_kernel_verified\",\"duplicate_count\":3,\"lean_toolchain\":\"leanprover/lean4:v4.37.1\"}," ++
    "{\"name\":\"Nat.add_comm\",\"repo\":\"leanprover/lean4\",\"type_sig\":\"n + m = m + n\",\"url\":\"https://example.com/2\",\"is_mathlib_core\":true,\"is_foundation_core\":true,\"t0_verified\":true,\"sorry_free\":true,\"lean_toolchain\":\"leanprover/lean4:v4.37.1\"}" ++
  "]}"

#guard (GigaLean.decode .signature sampleHitsJson).toOption.map Array.size == some 3
#guard (GigaLean.decode .signature sampleHitsJson).toOption.map (fun arr => arr[1]!.isCslibCore) == some true
#guard (GigaLean.decode .signature sampleHitsJson).toOption.map (fun arr => arr[1]!.isFoundationCore) == some true
#guard (GigaLean.decode .signature sampleHitsJson).toOption.map (fun arr => arr[1]!.t0Verified) == some true
#guard (GigaLean.decode .signature sampleHitsJson).toOption.map (fun arr => arr[1]!.duplicateCount) == some 3
#guard (GigaLean.decode .signature sampleHitsJson).toOption.map (fun arr => arr[2]!.isMathlibCore) == some true
#guard (GigaLean.decode .signature sampleHitsJson).toOption.map (fun arr => arr[0]!.leanToolchain) == some "leanprover/lean4:v4.36.0"
#guard GigaLean.isCslibCoreRepo "leanprover/cslib" == true
#guard GigaLean.isCslibCoreRepo "leanprover-community/mathlib4" == false
#guard GigaLean.extractLeanVersionTag "leanprover/lean4:v4.37.1" == "4.37.1"
#guard GigaLean.toolchainCompatible "leanprover/lean4:v4.37.1" "4.37.1" == true
#guard GigaLean.toolchainCompatible "leanprover/lean4:v4.36.0" "4.37.1" == false

open Lean Elab Command in
#eval show CommandElabM Unit from do
  let env ← getEnv
  let hits := (GigaLean.decode .signature sampleHitsJson).toOption.getD #[]
  let ranked := GigaLean.rankMatches env hits
  unless ranked[0]!.name == "Nat.add_comm" do
    throwError "Expected Nat.add_comm (in local env + foundation core + T0) to rank first"
  unless ranked[1]!.name == "Cslib.Automata.accepts" do
    throwError "Expected Cslib.Automata.accepts (foundation core + T0) to rank second ahead of external ref"
