package api

import (
	"codeberg.org/uhppoted/uhppoted-codegen/model/api/args"
	"codeberg.org/uhppoted/uhppoted-codegen/model/api/errors"
)

var GetEvent = Function{
	Name: "get event",
	Description: []string{
		"Retrieves the controller event at the requested index.",
	},
	Args: []args.Arg{
		args.Controller,
		args.EventIndex,
	},
	Response: "EventRecord",
	Errors: []errors.Error{
		errors.Timeout,
		errors.InvalidResponse,
		errors.EventNotFound,
		errors.EventOverwritten,
	},
}
