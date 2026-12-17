package api

import (
	"codeberg.org/uhppoted/uhppoted-codegen/model/api/args"
	"codeberg.org/uhppoted/uhppoted-codegen/model/api/errors"
)

var SetDoorPasscodes = Function{
	Name: "set door passcodes",
	Description: []string{
		"Sets the supervisor override codes for a controller door.",
		"Configures the door to use the first four valid passcodes (i.e. in the range [1..999999]) in the list of passcodes.",
	},
	Args: []args.Arg{
		args.Controller,
		args.Door,
		args.Passcodes,
	},
	Response: "bool",
	Errors: []errors.Error{
		errors.Timeout,
		errors.InvalidResponse,
	},
}
