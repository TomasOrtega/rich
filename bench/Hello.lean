import Rich

/-! Startup probe: the Lean counterpart of
`python -c "from rich import print; print('[bold magenta]Hello[/] :wave: world 42')"`. -/

def main : IO Unit :=
  Rich.print "[bold magenta]Hello[/] :wave: world 42"
