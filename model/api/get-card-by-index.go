package api

import (
	"codeberg.org/uhppoted/uhppoted-codegen/model/api/args"
	"codeberg.org/uhppoted/uhppoted-codegen/model/api/errors"
)

var GetCardByIndex = Function{
	Name: "get card by index",
	Description: []string{
		"Retrieves the stored card record at a given index from a controller.",
	},
	Args: []args.Arg{
		args.Controller,
		args.CardIndex,
	},
	Response: "CardRecord",
	Errors: []errors.Error{
		errors.Timeout,
		errors.InvalidResponse,
		errors.CardNotFound,
		errors.CardDeleted,
	},
}
