package api

import (
	"codeberg.org/uhppoted/uhppoted-codegen/model/api/args"
	"codeberg.org/uhppoted/uhppoted-codegen/model/api/errors"
)

var RestoreDefaultParameters = Function{
	Name: "restore default parameters",
	Description: []string{
		"Resets the controller to the manufacturer defaults.",
	},
	Args: []args.Arg{
		args.Controller,
	},
	Response: "bool",
	Errors: []errors.Error{
		errors.Timeout,
		errors.InvalidResponse,
	},
}
