import Rich.Markup

namespace Rich

/-- Print a string containing Rich markup to stdout (cf. `rich.print`). -/
def print (s : String) : IO Unit := IO.print (Markup.parse s).render

/-- Like `print`, with a trailing newline. -/
def println (s : String) : IO Unit := IO.println (Markup.parse s).render

end Rich
