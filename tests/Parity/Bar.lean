import tests.Harness
import Rich.Bar

namespace Tests.Parity.Bar
open Rich

def cases : Array Case := #[
  { name := "bar_basic", width := 40, run := fun c => do
      c.print (Bar.new 100 0 100)
      c.print (Bar.new 100 0 50)
      c.print (Bar.new 100 25 75)
      c.print (Bar.new 100 50 100)
      c.print (Bar.new 100 0 0)
      c.print (Bar.new 100 60 40)
      c.print (Bar.new 100 (-10) 200) },
  { name := "bar_eighths", width := 40, run := fun c => do
      for i in [0:17] do
        c.print (Bar.new 16 (i.toFloat / 2.0) (16 - i.toFloat / 3.0) (width := some 10))
      for i in [0:9] do
        c.print (Bar.new 80 i.toFloat (40 + i.toFloat) (width := some 10)) },
  { name := "bar_width_colors", width := 40, run := fun c => do
      c.print (Bar.new 10 2 7 (width := some 20) (color := "red"))
      c.print (Bar.new 10 2 7 (width := some 20) (color := "magenta") (bgcolor := "blue"))
      c.print (Bar.new 10 2.5 7.25 (width := some 13) (color := "#ff8800") (bgcolor := "rgb(10,20,30)"))
      c.print (Bar.new 10 0 10 (width := some 60) (color := "green"))
      c.print (Bar.new 3 1 2 (width := some 7))
      c.print (Bar.new 1.0 0.1 0.9) },
  { name := "bar_narrow", width := 5, run := fun c => do
      c.print (Bar.new 100 10 90)
      c.print (Bar.new 100 33 66 (width := some 3)) },
  { name := "bar_measure", width := 40, run := fun c => do
      for b in [Bar.new 10 0 5, Bar.new 10 0 5 (width := some 12), Bar.new 10 0 5 (width := some 60)] do
        let m := c.measure b (some c.options)
        c.print s!"{m.minimum} {m.maximum}" }
]

end Tests.Parity.Bar
