package api

import (
	"codeberg.org/uhppoted/uhppoted-codegen/model/api/args"
	"codeberg.org/uhppoted/uhppoted-codegen/model/api/errors"
)

var SetTimeProfile = Function{
	Name: "set time profile",
	Description: []string{
		"Adds or updates a time profile on a controller.",
	},
	Args: []args.Arg{
		args.Controller,
		args.TimeProfile,
	},
	Response: "bool",
	Errors: []errors.Error{
		errors.Timeout,
		errors.InvalidResponse,
	},
}
