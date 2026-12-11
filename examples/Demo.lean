import Rich

def main : IO Unit := do
  Rich.println "Hello, [bold magenta]World[/bold magenta]!"
  Rich.println "[italic green]italic green[/] and [bold white on blue] bold on blue [/]"
  Rich.println "[#ff8800]truecolor orange[/] and [color(39)]256-color[/]"
  Rich.println "escaped \\[not a tag]"
