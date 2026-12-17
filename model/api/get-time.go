package api

import (
	"codeberg.org/uhppoted/uhppoted-codegen/model/api/args"
	"codeberg.org/uhppoted/uhppoted-codegen/model/api/errors"
)

var GetTime = Function{
	Name: "get time",
	Description: []string{
		"Retrieves the controller date and time.",
	},
	Args: []args.Arg{
		args.Controller,
	},
	Response: "datetime",
	Errors: []errors.Error{
		errors.Timeout,
		errors.InvalidResponse,
	},
}
