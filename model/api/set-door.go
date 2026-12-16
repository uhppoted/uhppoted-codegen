package api

import (
	"codeberg.org/uhppoted/uhppoted-codegen/model/api/args"
)

var SetDoor = Function{
	Name: "set door",
	Description: []string{
		"Sets a controller door control mode and open delay.",
	},
	Args: []args.Arg{
		args.Controller,
		args.Door,
		args.Mode,
		args.Delay,
	},
	Response: "{mode, delay}",
}
