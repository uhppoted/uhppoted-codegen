package api

import (
	"codeberg.org/uhppoted/uhppoted-codegen/model/api/args"
	"codeberg.org/uhppoted/uhppoted-codegen/model/api/errors"
)

var SetEventIndex = Function{
	Name: "set event index",
	Description: []string{
		"Sets the 'downloaded event' index for the controller.",
	},
	Args: []args.Arg{
		args.Controller,
		args.EventIndex,
	},
	Response: "bool",
	Errors: []errors.Error{
		errors.Timeout,
		errors.InvalidResponse,
	},
}
