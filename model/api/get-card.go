package api

import (
	"codeberg.org/uhppoted/uhppoted-codegen/model/api/args"
	"codeberg.org/uhppoted/uhppoted-codegen/model/api/errors"
)

var GetCard = Function{
	Name: "get card",
	Description: []string{
		"Retrieves the stored record for a card number from a controller.",
	},
	Args: []args.Arg{
		args.Controller,
		args.CardNumber,
	},
	Response: "CardRecord",
	Errors: []errors.Error{
		errors.Timeout,
		errors.InvalidResponse,
		errors.CardNotFound,
	},
}
