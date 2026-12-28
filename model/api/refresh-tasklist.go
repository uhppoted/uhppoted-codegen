package api

import (
	"codeberg.org/uhppoted/uhppoted-codegen/model/api/args"
	"codeberg.org/uhppoted/uhppoted-codegen/model/api/errors"
)

var RefreshTaskList = Function{
	Name: "refresh tasklist",
	Description: []string{
		"Moves all pending scheduled tasks to the active tasks list.",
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
