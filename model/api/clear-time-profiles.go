package api

import (
	"codeberg.org/uhppoted/uhppoted-codegen/model/api/args"
	"codeberg.org/uhppoted/uhppoted-codegen/model/api/errors"
)

var ClearTimeProfiles = Function{
	Name: "clear time profiles",
	Description: []string{
		"Deletes all time profiles from a controller.",
	},
	Args: []args.Arg{
		args.Controller,
	},
	Response: "TimeProfile",
	Errors: []errors.Error{
		errors.Timeout,
		errors.InvalidResponse,
	},
}
