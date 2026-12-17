package api

import (
	"codeberg.org/uhppoted/uhppoted-codegen/model/api/args"
	"codeberg.org/uhppoted/uhppoted-codegen/model/api/errors"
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
	Errors: []errors.Error{
		errors.Timeout,
		errors.InvalidResponse,
	},
}
