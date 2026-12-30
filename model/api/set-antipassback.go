package api

import (
	"codeberg.org/uhppoted/uhppoted-codegen/model/api/args"
	"codeberg.org/uhppoted/uhppoted-codegen/model/api/errors"
)

var SetAntiPassback = Function{
	Name: "set anti-passback",
	Description: []string{
		"Sets a controller anti-passback mode.",
	},
	Args: []args.Arg{
		args.Controller,
		args.AntiPassback,
	},
	Response: "bool",
	Errors: []errors.Error{
		errors.Timeout,
		errors.InvalidResponse,
	},
}
