package api

import (
	"codeberg.org/uhppoted/uhppoted-codegen/model/api/args"
	"codeberg.org/uhppoted/uhppoted-codegen/model/api/errors"
)

var SetIPv4 = Function{
	Name: "set IPv4",
	Description: []string{
		"Sets the controller IPv4 address, netmask and gateway.",
	},
	Args: []args.Arg{
		args.Controller,
		args.Address,
		args.Netmask,
		args.Gateway,
	},
	Response: "bool",
	Errors: []errors.Error{
		errors.Timeout,
		errors.InvalidResponse,
	},
}
