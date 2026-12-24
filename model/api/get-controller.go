package api

import (
	"codeberg.org/uhppoted/uhppoted-codegen/model/api/args"
	"codeberg.org/uhppoted/uhppoted-codegen/model/api/errors"
)

var GetController = Function{
	Name: "get controller",
	Description: []string{
		"Retrieves the controller network configuration and firmware version for a controller.",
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
