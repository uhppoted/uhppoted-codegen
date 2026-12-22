package api

import (
	"codeberg.org/uhppoted/uhppoted-codegen/model/api/args"
	"codeberg.org/uhppoted/uhppoted-codegen/model/api/errors"
)

var DeleteCard = Function{
	Name: "delete card",
	Description: []string{
		"Deletes the card record for the corresponding card number from a controller.",
	},
	Args: []args.Arg{
		args.Controller,
		args.CardNumber,
	},
	Response: "bool",
	Errors: []errors.Error{
		errors.Timeout,
		errors.InvalidResponse,
	},
}
