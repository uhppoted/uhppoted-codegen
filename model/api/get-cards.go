package api

import (
	"codeberg.org/uhppoted/uhppoted-codegen/model/api/args"
	"codeberg.org/uhppoted/uhppoted-codegen/model/api/errors"
)

var GetCards = Function{
	Name: "get cards",
	Description: []string{
		"Retrieves the number of cards stored on a controller.",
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
