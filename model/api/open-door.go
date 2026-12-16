package api

import (
	"codeberg.org/uhppoted/uhppoted-codegen/model/api/args"
)

var OpenDoor = Function{
	Name: "open door",
	Description: []string{
		"Remotely unlocks a controller door.",
	},
	Args: []args.Arg{
		args.Controller,
		args.Door,
	},
	Response: "bool",
}
