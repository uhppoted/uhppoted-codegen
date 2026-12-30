package api

import (
	"codeberg.org/uhppoted/uhppoted-codegen/model/api/args"
	"codeberg.org/uhppoted/uhppoted-codegen/model/api/errors"
)

var GetAntiPassback = Function{
	Name: "get anti-passback",
	Description: []string{
		"Retrieves a controller's anti-passback mode.",
	},
	Args: []args.Arg{
		args.Controller,
	},
	Response: "antipassback",
	Errors: []errors.Error{
		errors.Timeout,
		errors.InvalidResponse,
	},
}
