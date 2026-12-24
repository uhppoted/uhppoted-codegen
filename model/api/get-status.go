package api

import (
	"codeberg.org/uhppoted/uhppoted-codegen/model/api/args"
	"codeberg.org/uhppoted/uhppoted-codegen/model/api/errors"
)

var GetStatus = Function{
	Name: "get status",
	Description: []string{
		"Retrieves the current controller state and most recent event (if any) from a controller.",
	},
	Args: []args.Arg{
		args.Controller,
	},
	Response: "StatusRecord",
	Errors: []errors.Error{
		errors.Timeout,
		errors.InvalidResponse,
	},
}
