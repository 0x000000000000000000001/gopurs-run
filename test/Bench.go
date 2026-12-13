package bench

import "runtime"

func Gc() {
	runtime.GC()
}
