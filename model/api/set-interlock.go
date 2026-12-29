package api

import (
	"codeberg.org/uhppoted/uhppoted-codegen/model/api/args"
	"codeberg.org/uhppoted/uhppoted-codegen/model/api/errors"
)

var SetInterlock = Function{
	Name: "set interlock",
	Description: []string{
		"Configures the controller door interlock mode.",
	},
	Args: []args.Arg{
		args.Controller,
		args.Interlock,
	},
	Response: "bool",
	Errors: []errors.Error{
		errors.Timeout,
		errors.InvalidResponse,
	},
}
