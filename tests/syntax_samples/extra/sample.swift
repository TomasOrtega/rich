import Foundation

/// A shape protocol.
protocol Shape { func area() -> Double }

struct Circle: Shape {
    let radius: Double
    func area() -> Double { return .pi * radius * radius }
}

let shapes: [Shape] = [Circle(radius: 2)]
for s in shapes where s.area() > 1 {
    print("Area: \(s.area())")
}
let url = NSURL(string: "https://example.com")
var dict = NSMutableDictionary()
