import Rich
import Rich.ReprDerive
open Rich

namespace Docs.Pretty

-- docs:start
structure Planet where
  name : String
  moons : List String
  massKg : Float
  habitable : Bool := false
deriving ToPretty

def run (console : Console) : IO Unit := do
  let planets : List Planet := [
    { name := "Earth", moons := ["Moon"], massKg := 5.972e24, habitable := true },
    { name := "Mars", moons := ["Phobos", "Deimos"], massKg := 6.417e23 }]
  console.print (Pretty.new planets)
  console.printJson (some "{\"name\": \"rich\", \"lean\": true, \"version\": [4, 33]}")
-- docs:end

end Docs.Pretty
