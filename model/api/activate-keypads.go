package api

import (
	"codeberg.org/uhppoted/uhppoted-codegen/model/api/args"
	"codeberg.org/uhppoted/uhppoted-codegen/model/api/errors"
)

var ActivateKeypads = Function{
	Name: "activate keypads",
	Description: []string{
		"Enables/disables the keypads associated with a card reader.",
	},
	Args: []args.Arg{
		args.Controller,
		args.Keypads,
	},
	Response: "bool",
	Errors: []errors.Error{
		errors.Timeout,
		errors.InvalidResponse,
	},
}
