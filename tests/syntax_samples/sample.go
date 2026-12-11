// Package main demonstrates Go.
package main

import (
	"fmt"
	"strings"
)

type Animal interface {
	Sound() string
}

type Dog struct {
	Name string `json:"name"`
	Age  int
}

func (d *Dog) Sound() string { return "woof" }

const Pi = 3.14159

func main() {
	animals := []Animal{&Dog{Name: "rex", Age: 3}}
	ch := make(chan int, 10)
	go func() { ch <- 42 }()
	for i, a := range animals {
		fmt.Printf("%d: %s\n", i, strings.ToUpper(a.Sound()))
	}
	select {
	case v := <-ch:
		fmt.Println(v, 'x', 0x1F, 1e9, nil, true)
	default:
	}
	defer fmt.Println(`raw
string`)
}
