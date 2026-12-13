package examples

import "time"

func SetTimeout(ms int64, f func()) {
	time.AfterFunc(time.Duration(ms)*time.Millisecond, f)
}
