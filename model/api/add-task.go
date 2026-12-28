package api

import (
	"codeberg.org/uhppoted/uhppoted-codegen/model/api/args"
	"codeberg.org/uhppoted/uhppoted-codegen/model/api/errors"
)

var AddTask = Function{
	Name: "add task",
	Description: []string{
		"Creates or updates a scheduled task on a controller.",
		"The task is pending until activated by the refresh-tasklist command.",
	},
	Args: []args.Arg{
		args.Controller,
		args.Task,
	},
	Response: "bool",
	Errors: []errors.Error{
		errors.Timeout,
		errors.InvalidResponse,
	},
}
