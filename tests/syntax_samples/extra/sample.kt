package demo

import kotlin.math.sqrt

data class Point(val x: Double, val y: Double) {
    fun norm(): Double = sqrt(x * x + y * y)
}

fun main(args: Array<String>) {
    val pts = listOf(Point(3.0, 4.0), Point(1.0, 1.0))
    for (p in pts) println("norm=${p.norm()} of $p")
    val m = mapOf("a" to 1) // comment
    when (m.size) { 1 -> println('1') else -> {} }
}
