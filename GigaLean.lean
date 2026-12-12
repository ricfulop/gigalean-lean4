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
  deriving Repr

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
      else row.getObjValAs? String "type_sig"
    return { name, repo, detail, url }

def search (index : Index) (query : String) : IO (Array Match) := do
  unless (← IO.getEnv "GIGALEAN_ALLOW_SEARCH") == some "1" do
    throw <| IO.userError "Network disabled. Review the query, then set GIGALEAN_ALLOW_SEARCH=1 for this Lean process."
  let base := (← IO.getEnv "GIGALEAN_URL").getD "https://api.gigalean.org"
  unless (base.startsWith "https://" || base.startsWith "http://127.0.0.1:" ||
          base.startsWith "http://localhost:") && !base.contains "@" && !base.contains "?" && !base.contains "#" do
    throw <| IO.userError "GIGALEAN_URL must use HTTPS or loopback HTTP."
  let endpoint := match index with
    | .paper => "papers"
    | .missing => "leaderboard"
    | _ => "typesearch"
  let q := if index == .theoremName then "\"" ++ query ++ "\"" else query
  let response ← IO.Process.output { cmd := "curl", args := #[
    "-q", "-fsS", "--globoff", "--get", "--max-time", "30", "--connect-timeout", "5",
    "--data-urlencode", "q=" ++ q, "--data-urlencode", "limit=10",
    "--data-urlencode", "include_upstream=false", "--url", s!"{base.dropSuffix "/"}/api/v1/{endpoint}"] }
  unless response.exitCode == 0 do throw <| IO.userError response.stderr
  IO.ofExcept (decode index response.stdout)

def display (index : Index) (query : String) : CommandElabM Unit := do
  let rows ← search index query
  if rows.isEmpty then logInfo "No matching declarations or papers."
  for row in rows do
    let found := (← getEnv).contains row.name.toName
    let status := if found then " · name in local environment" else ""
    logInfo m!"{row.name}  {row.repo}{status}\n{row.detail}\n{row.url}"

elab "#gl_search " q:str : command => display .theoremName q.getString
elab "#gl_type " q:str : command => display .signature q.getString
elab "#gl_paper " q:str : command => display .paper q.getString
elab "#gl_missing " q:str : command => display .missing q.getString

elab "gl_goal" : tactic => do
  let target ← Elab.Tactic.getMainTarget
  logInfo m!"Local goal\n{← Meta.ppExpr target}"

end GigaLean
