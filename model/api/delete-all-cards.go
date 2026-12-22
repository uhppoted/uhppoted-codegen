package api

import (
	"codeberg.org/uhppoted/uhppoted-codegen/model/api/args"
	"codeberg.org/uhppoted/uhppoted-codegen/model/api/errors"
)

var DeleteAllCards = Function{
	Name: "delete all cards",
	Description: []string{
		"Deletes all card records from a controller.",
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
