package api

import (
	"codeberg.org/uhppoted/uhppoted-codegen/model/api/args"
	"codeberg.org/uhppoted/uhppoted-codegen/model/api/errors"
)

var RecordSpecialEvents = Function{
	Name: "record special events",
	Description: []string{
		"Enables/disables additional events i.e. door locked/unlocked, warnings, etc.",
	},
	Args: []args.Arg{
		args.Controller,
		args.EnableSpecialEvents,
	},
	Response: "bool",
	Errors: []errors.Error{
		errors.Timeout,
		errors.InvalidResponse,
	},
}
