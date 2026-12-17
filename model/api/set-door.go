package api

import (
	"codeberg.org/uhppoted/uhppoted-codegen/model/api/args"
	"codeberg.org/uhppoted/uhppoted-codegen/model/api/errors"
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
	Errors: []errors.Error{
		errors.Timeout,
		errors.InvalidResponse,
		errors.InvalidDoorControlMode,
	},
}
