package api

import (
	"codeberg.org/uhppoted/uhppoted-codegen/model/api/args"
)

var SetListener = Function{
	Name: "set listener",
	Description: []string{
		"Sets the controller event listener IPv4 address:port and the auto-update interval.",
	},
	Args: []args.Arg{
		args.Controller,
		args.ListenerAddrPort,
		args.Interval,
	},
	Response: "bool",
}
