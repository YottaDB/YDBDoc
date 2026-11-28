// Update a multi-region database using ACID transactions
// This program is part of the exercises in the YottaDB Acculturation Guide at
//   https://docs.yottadb.com/AcculturationGuide/acculturation.html and its use is discussed there.
// For the sake of simplicity, this program does no error handling.
package main

import (
	"math/rand"
	"strconv"
	"time"

	"lang.yottadb.com/go/yottadb/v2"
)

func main() {
	defer yottadb.Shutdown(yottadb.MustInit())
	conn := yottadb.NewConn()

	for { // loop for ever
		conn.TransactionFast(nil, func() { // a transaction that updates 3 regions
			lastHorse := conn.Node("^Horse", "").Prev() // last node of ^Horse
			lasttime, _ := strconv.Atoi(lastHorse.Subscript(-1))
			// currtime is string of microseconds since Jan 1, 1970 UTC; if another process committed
			// a later time, use the next microsecond after it so that this update is appended after the last node
			currtime := strconv.Itoa(max(int(time.Now().UnixNano()/1e3), lasttime+1))
			xyzrandi := int(rand.Uint32())

			conn.Node("^Delta", currtime).Set(xyzrandi)
			lastvali := conn.Node("^Crab", "").Prev().GetInt()
			conn.Node("^Crab", currtime).Set(lastvali - xyzrandi)
			conn.Node("^Horse", currtime).Set(lastHorse.GetInt() + xyzrandi)
		})
		time.Sleep(500 * time.Millisecond)
	}
}
