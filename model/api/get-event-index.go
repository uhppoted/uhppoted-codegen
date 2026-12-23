package api

import (
	"codeberg.org/uhppoted/uhppoted-codegen/model/api/args"
	"codeberg.org/uhppoted/uhppoted-codegen/model/api/errors"
)

var GetEventIndex = Function{
	Name: "get event index",
	Description: []string{
		"Retrieves the 'downloaded event' index from the controller.",
	},
	Args: []args.Arg{
		args.Controller,
	},
	Response: "uint32",
	Errors: []errors.Error{
		errors.Timeout,
		errors.InvalidResponse,
	},
}
