package api

import (
	"codeberg.org/uhppoted/uhppoted-codegen/model/api/args"
	"codeberg.org/uhppoted/uhppoted-codegen/model/api/errors"
)

var GetController = Function{
	Name: "get controller",
	Description: []string{
		"Retrieves the controller information for a single UHPPOTE controller.",
	},
	Args: []args.Arg{
		args.Controller,
	},
	Response: "ControllerRecord",
	Errors: []errors.Error{
		errors.Timeout,
		errors.InvalidResponse,
	},
}
