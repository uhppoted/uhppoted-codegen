package api

import (
	"codeberg.org/uhppoted/uhppoted-codegen/model/api/args"
	"codeberg.org/uhppoted/uhppoted-codegen/model/api/errors"
)

var ClearTaskList = Function{
	Name: "clear tasklist",
	Description: []string{
		"Deletes all pending and active scheduled tasks.",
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
