package api

import (
	"codeberg.org/uhppoted/uhppoted-codegen/model/api/args"
	"codeberg.org/uhppoted/uhppoted-codegen/model/api/errors"
)

var PutCard = Function{
	Name: "put card",
	Description: []string{
		"Adds or updates a card record on a controller.",
	},
	Args: []args.Arg{
		args.Controller,
		args.Card,
	},
	Response: "bool",
	Errors: []errors.Error{
		errors.Timeout,
		errors.InvalidResponse,
	},
}
