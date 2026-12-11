import Rich
open Rich

namespace Docs.Progress

-- docs:start
def run (console : Console) : IO Unit := do
  let columns := #[SpinnerColumn.new,
    TextColumn.new "[progress.description]{task.description}",
    BarColumn.new, TaskProgressColumn.new, TimeRemainingColumn.new]
  let progress ← Progress.new columns (console := some console) (autoRefresh := false)
  let _ ← progress.addTask "Downloading" (total := some 100) (completed := .int 75)
  let _ ← progress.addTask "Processing" (total := some 100) (completed := .int 40)
  let _ ← progress.addTask "Uploading" (total := some 100) (completed := .int 5)
  -- In a program, use `progress.withProgress` or `track` to draw it live.
  console.print (← progress.getRenderable)
-- docs:end

end Docs.Progress
