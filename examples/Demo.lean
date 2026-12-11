import Rich.Terminal

def main : IO Unit := do
  IO.println s!"terminal size: {← Rich.Terminal.size? 1}"
