package api

import (
	"codeberg.org/uhppoted/uhppoted-codegen/model/api/args"
	"codeberg.org/uhppoted/uhppoted-codegen/model/api/errors"
)

var SetTime = Function{
	Name: "set time",
	Description: []string{
		"Sets the controller date and time.",
	},
	Args: []args.Arg{
		args.Controller,
		args.DateTime,
	},
	Response: "datetime",
	Errors: []errors.Error{
		errors.Timeout,
		errors.InvalidResponse,
	},
}
