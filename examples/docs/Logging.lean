import Rich
open Rich

namespace Docs.Logging

-- docs:start
def run (console : Console) : IO Unit := do
  -- Lean has no runtime stack frames, so the source location is passed explicitly.
  console.log "Server starting" (file := some "Main.lean") (lineNo := some 12)
  console.log "Listening on [bold]http://localhost:8080[/]"
    (file := some "Main.lean") (lineNo := some 18)
  let stats := PyValue.dict #[(.str "requests", .int 128), (.str "errors", .int 0)]
  console.log (Pretty.new stats) (file := some "Stats.lean") (lineNo := some 40)
-- docs:end

end Docs.Logging
