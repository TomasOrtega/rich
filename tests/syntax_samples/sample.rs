//! Crate docs
use std::collections::HashMap;
use std::fmt::{self, Display};

/// A shape.
#[derive(Debug, Clone, PartialEq)]
pub enum Shape {
    Circle { r: f64 },
    Rect(f64, f64),
}

impl Display for Shape {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Shape::Circle { r } => write!(f, "circle({r:.2})"),
            Shape::Rect(w, h) => write!(f, "rect({}x{})", w, h),
        }
    }
}

fn main() {
    let mut counts: HashMap<&str, usize> = HashMap::new();
    let shapes = vec![Shape::Circle { r: 1.0 }, Shape::Rect(2.0, 3_000.5)];
    for s in &shapes {
        *counts.entry("shape").or_insert(0) += 1;
        println!("{} {:?}", s, s);
    }
    let raw = r#"raw "string""#;
    let byte = b'x';
    let n: u32 = 0xff_u32 + 0b1010 + 1e3 as u32;
    if let Some(v) = counts.get("shape") { assert!(*v > 0, "{}", raw); }
    let _closure = |x: i32| -> i32 { x * 2 };
}
