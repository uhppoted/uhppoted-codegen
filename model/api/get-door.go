package api

import (
	"codeberg.org/uhppoted/uhppoted-codegen/model/api/args"
)

var GetDoor = Function{
	Name: "get door",
	Description: []string{
		"Retrieves a controller door control mode and open delay.",
	},
	Args: []args.Arg{
		args.Controller,
		args.Door,
	},
	Response: "{mode, delay}",
}
