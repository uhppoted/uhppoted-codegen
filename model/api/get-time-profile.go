package api

import (
	"codeberg.org/uhppoted/uhppoted-codegen/model/api/args"
	"codeberg.org/uhppoted/uhppoted-codegen/model/api/errors"
)

var GetTimeProfile = Function{
	Name: "get time profile",
	Description: []string{
		"Retrieves the requested time profile from a controller.",
	},
	Args: []args.Arg{
		args.Controller,
		args.ProfileID,
	},
	Response: "TimeProfile",
	Errors: []errors.Error{
		errors.Timeout,
		errors.InvalidResponse,
		errors.TimeProfileNotFound,
	},
}
