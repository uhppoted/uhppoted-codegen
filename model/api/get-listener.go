package api

import (
	"codeberg.org/uhppoted/uhppoted-codegen/model/api/args"
)

var GetListener = Function{
	Name: "get listener",
	Description: []string{
		"Retrieves the controller event listener IPv4 address:port and the auto-update interval.",
	},
	Args: []args.Arg{
		args.Controller,
	},
	Response: "(IPv4AddrPort, interval)",
}
