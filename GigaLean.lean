import Lean

namespace GigaLean
open Lean Elab Command

inductive Index where
  | theoremName | signature | paper | missing
  deriving BEq

structure Match where
  name : String
  repo : String
  detail : String
  url : String
  isMathlibCore : Bool := false
  sorryFree : Bool := true
  deriving Repr, BEq, Inhabited

private def trimStr (s : String) : String := s.trimAscii.toString

def isMathlibCoreRepo (repo : String) : Bool :=
  let r := (trimStr repo).toLower
  r == "leanprover-community/mathlib4" || r == "mathlib4" ||
  r == "leanprover/lean4" || r == "leanprover-community/batteries" ||
  r == "leanprover-community/aesop" || r == "leanprover-community/quote4" ||
  r == "leanprover-community/importgraph" || r == "leanprover-community/proofwidgets4" ||
  r.endsWith "/mathlib4" || r.endsWith "/lean4" || r.endsWith "/batteries"

def decode (index : Index) (body : String) : Except String (Array Match) := do
  let payload ← Json.parse body
  let key := match index with
    | .paper => "papers"
    | .missing => "entries"
    | _ => "hits"
  let rows ← payload.getObjValAs? (Array Json) key
  rows[:10].toArray.mapM fun row => do
    let name ← row.getObjValAs? String (if index == .paper then "paper_id" else "name")
    let repo ← row.getObjValAs? String "repo"
    let url ← row.getObjValAs? String "url"
    let detail ← if index == .paper then do
        let count ← row.getObjValAs? Nat "file_count"
        pure s!"{count} files"
      else
        match row.getObjValAs? String "source_header" with
        | .ok hdr => if (trimStr hdr).isEmpty then row.getObjValAs? String "type_sig" else pure hdr
        | .error _ => row.getObjValAs? String "type_sig"
    let isMathlibCore := match row.getObjValAs? Bool "is_mathlib_core" with
      | .ok b => b
      | .error _ => isMathlibCoreRepo repo
    let sorryFree := match row.getObjValAs? Bool "sorry_free" with
      | .ok b => b
      | .error _ => true
    return { name, repo, detail, url, isMathlibCore, sorryFree }

def rankMatches (env : Environment) (rows : Array Match) : Array Match :=
  let score (m : Match) : Nat :=
    (if env.contains m.name.toName then 100 else 0) +
    (if m.isMathlibCore then 20 else 0) +
    (if m.sorryFree then 5 else 0)
  rows.qsort fun a b => score a > score b

private def validatedBase : IO String := do
  unless (← IO.getEnv "GIGALEAN_ALLOW_SEARCH") == some "1" do
    throw <| IO.userError "Network disabled. Review the query, then set GIGALEAN_ALLOW_SEARCH=1 for this Lean process."
  let base := (← IO.getEnv "GIGALEAN_URL").getD "https://api.gigalean.org"
  unless (base.startsWith "https://" || base.startsWith "http://127.0.0.1:" ||
          base.startsWith "http://localhost:") && !base.contains "@" && !base.contains "?" && !base.contains "#" do
    throw <| IO.userError "GIGALEAN_URL must use HTTPS or loopback HTTP."
  return (base.dropSuffix "/").toString

private def authArgs : IO (Array String) := do
  match (← IO.getEnv "GIGALEAN_KEY") with
  | some k =>
    let tk := trimStr k
    if tk.isEmpty then pure #[] else pure #["-H", s!"X-GigaLean-Key: {tk}"]
  | none => pure #[]

def search (index : Index) (query : String) : IO (Array Match) := do
  let base ← validatedBase
  let endpoint := match index with
    | .paper => "papers"
    | .missing => "leaderboard"
    | _ => "typesearch"
  let q := if index == .theoremName then "\"" ++ query ++ "\"" else query
  let mut args : Array String := #[
    "-q", "-fsS", "--globoff", "--get", "--max-time", "30", "--connect-timeout", "5",
    "--data-urlencode", "q=" ++ q, "--data-urlencode", "limit=10",
    "--data-urlencode", "include_upstream=false"
  ]
  if index == .theoremName || index == .signature then
    args := args ++ #[
      "--data-urlencode", "exclude_private=true",
      "--data-urlencode", "prefer_mathlib=true"
    ]
    if (← IO.getEnv "GIGALEAN_SORRY_FREE") == some "1" then
      args := args ++ #["--data-urlencode", "sorry_free=true"]
    match (← IO.getEnv "GIGALEAN_LEAN_VERSION") with
    | some v =>
      let tv := trimStr v
      if !tv.isEmpty then args := args ++ #["--data-urlencode", "lean_version=" ++ tv]
    | none =>
      if (← IO.getEnv "GIGALEAN_PIN_LEAN_VERSION") == some "1" then
        args := args ++ #["--data-urlencode", "lean_version=" ++ Lean.versionString]
  args := args ++ (← authArgs) ++ #["--url", s!"{base}/api/v1/{endpoint}"]
  let response ← IO.Process.output { cmd := "curl", args }
  unless response.exitCode == 0 do throw <| IO.userError response.stderr
  IO.ofExcept (decode index response.stdout)

def translate (source : String) (reg : String := "est") : IO String := do
  let base ← validatedBase
  let body := Json.compress (Json.mkObj [("source", Json.str source), ("register", Json.str reg)])
  let args := #[
    "-q", "-fsS", "--globoff", "--max-time", "30", "--connect-timeout", "5",
    "-X", "POST", "-H", "Content-Type: application/json",
    "--data-raw", body
  ] ++ (← authArgs) ++ #["--url", s!"{base}/api/v1/translate"]
  let response ← IO.Process.output { cmd := "curl", args }
  unless response.exitCode == 0 do throw <| IO.userError response.stderr
  let payload ← IO.ofExcept (Json.parse response.stdout)
  match payload.getObjValAs? String "english" with
  | .ok s => pure s
  | .error _ =>
    match payload.getObjValAs? String "translation" with
    | .ok s => pure s
    | .error _ => pure response.stdout

private def formatMatch (env : Environment) (isDecl : Bool) (row : Match) : MessageData :=
  let found := env.contains row.name.toName
  let badge :=
    if !isDecl then ""
    else if found then " · in local env (directly callable)"
    else if row.isMathlibCore then " · Mathlib/Core"
    else " · external ref"
  m!"{row.name}  {row.repo}{badge}\n{row.detail}\n{row.url}"

def display (index : Index) (query : String) : CommandElabM Unit := do
  let env ← getEnv
  let raw ← search index query
  let isDecl := index == .theoremName || index == .signature
  let rows := if isDecl then rankMatches env raw else raw
  if rows.isEmpty then logInfo "No matching declarations or papers."
  for row in rows do
    logInfo (formatMatch env isDecl row)

elab "#gl_search " q:str : command => display .theoremName q.getString
elab "#gl_type " q:str : command => display .signature q.getString
elab "#gl_paper " q:str : command => display .paper q.getString
elab "#gl_missing " q:str : command => display .missing q.getString
elab "#gl_translate " src:str : command => do
  let out ← translate src.getString
  logInfo m!"Lean → English (EST)\n{out}"

elab "gl_goal" : tactic => do
  let target ← Elab.Tactic.getMainTarget
  logInfo m!"Local goal\n{← Meta.ppExpr target}"

elab "gl_search_goal" : tactic => do
  let target ← Elab.Tactic.getMainTarget
  let targetStr := (← Meta.ppExpr target).pretty
  let query := "|- " ++ targetStr
  let env ← getEnv
  let rows := rankMatches env (← search .signature query)
  if rows.isEmpty then
    logInfo m!"GigaLean goal search ({query}): no matching declarations."
  else
    logInfo m!"GigaLean goal search ({query}) · {rows.size} ranked candidates:"
    for row in rows do
      logInfo (formatMatch env true row)

end GigaLean
