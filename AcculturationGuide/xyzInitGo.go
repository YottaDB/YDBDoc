package main

import "lang.yottadb.com/go/yottadb/v2"

func main() {
	defer yottadb.Shutdown(yottadb.MustInit())
	conn := yottadb.NewConn()

	// remove existing global variable trees
	conn.Node("^Crab").Kill()
	conn.Node("^Delta").Kill()
	conn.Node("^Horse").Kill()
	// set initial values for ^Crab and ^Horse
	conn.Node("^Crab", "0").Set("0")
	conn.Node("^Horse", "0").Set("0")
}
