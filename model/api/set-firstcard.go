package api

import (
	"codeberg.org/uhppoted/uhppoted-codegen/model/api/args"
	"codeberg.org/uhppoted/uhppoted-codegen/model/api/errors"
)

var SetFirstCard = Function{
	Name: "set firstcard",
	Description: []string{
		"Configures the firstcard mode for a controller door.",
	},
	Args: []args.Arg{
		args.Controller,
		args.Door,
		args.FirstCard,
	},
	Response: "bool",
	Errors: []errors.Error{
		errors.Timeout,
		errors.InvalidResponse,
	},
}
