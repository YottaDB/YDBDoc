// Verify ACID properties of a backed up database
// This program is part of the exercises in the YottaDB Acculturation Guide at
// https://docs.yottadb.com/AcculturationGuide/acculturation.html and its use is discussed there.
// For the sake of simplicity, this program does no error handling.
package main

import (
	"fmt"
	"os"

	"lang.yottadb.com/go/yottadb/v2"
)

// subscript returns the last subscript of n, or "" if n is nil (i.e. no more nodes)
func subscript(n *yottadb.Node) string {
	if n == nil {
		return ""
	}
	return n.Subscript(-1)
}

func main() {
	handle := yottadb.MustInit()
	defer yottadb.Shutdown(handle)
	conn := yottadb.NewConn()

	// nCrab, nDelta, nHorse track the current ^Crab(), ^Delta(), and ^Horse() nodes as iteration proceeds
	nCrab := conn.Node("^Crab", "0")
	nDelta := conn.Node("^Delta", "0")
	nHorse := conn.Node("^Horse", "0")
	sDelta := 0

	// Iterate over nodes in database and verify ACID properties
	for {
		// find next nodes; if last node of all three global variables reached without any errors, quit signaling success
		nCrab = nCrab.Next()
		nDelta = nDelta.Next()
		nHorse = nHorse.Next()
		if nCrab == nil && nDelta == nil && nHorse == nil {
			break
		}
		// Confirm that timestamps (subscripts) of ^Crab(), ^Delta(), and ^Horse() match; if not exit with failure code
		tCrab, tDelta, tHorse := subscript(nCrab), subscript(nDelta), subscript(nHorse)
		if tDelta != tCrab || tCrab != tHorse {
			fmt.Println("ACID fail: tDelta=", tDelta, "; tCrab=", tCrab, "; tHorse=", tHorse)
			yottadb.Shutdown(handle)
			os.Exit(1)
		}
		// Confirm that sum of ^Crab() and ^Horse() nodes is zero; if not exit with failure code
		vCrab, vHorse := nCrab.GetInt(), nHorse.GetInt()
		if 0 != vCrab+vHorse {
			fmt.Println("ACID fail: ^Crab(", tCrab, ")=", vCrab, "; ^Horse(", tHorse, ")=", vHorse)
			yottadb.Shutdown(handle)
			os.Exit(2)
		}
		// Confirm that value of ^Horse() node is equal to the sum of ^Delta() nodes from 0 through this timestamp
		sDelta += nDelta.GetInt()
		if sDelta != vHorse {
			fmt.Println("ACID fail: Sum ^Delta(0:", tDelta, ")=", sDelta, "^Horse(", tHorse, ")=", vHorse)
			yottadb.Shutdown(handle)
			os.Exit(3)
		}
	}
	fmt.Println("ACID test pass")
}
