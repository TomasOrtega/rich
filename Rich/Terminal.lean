/-!
# Terminal queries

The terminal size of a standard stream (rich uses `os.get_terminal_size`),
implemented with a small C shim (`c/rich_ffi.c`).
-/

namespace Rich.Terminal

@[extern "rich_terminal_size"]
opaque terminalSizeRaw (fd : UInt32) (nonce : UInt64) : UInt64

/-- `(columns, rows)` of the terminal attached to file descriptor `fd`, if any. -/
def size? (fd : UInt32) : IO (Option (Nat × Nat)) := do
  let nonce ← IO.monoNanosNow
  let v := terminalSizeRaw fd nonce.toUInt64
  if v == 0 then return none
  return some ((v >>> 32).toNat, (v &&& 0xFFFFFFFF).toNat)

end Rich.Terminal
