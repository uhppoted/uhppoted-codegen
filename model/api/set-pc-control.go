package api

import (
	"codeberg.org/uhppoted/uhppoted-codegen/model/api/args"
	"codeberg.org/uhppoted/uhppoted-codegen/model/api/errors"
)

var SetPCControl = Function{
	Name: "set PC control",
	Description: []string{
		"Enables/disables remote access control.",
		"If enabled, the access controller will revert to local access control management if no message is received from the host for 30 seconds.",
	},
	Args: []args.Arg{
		args.Controller,
		args.RemoteAccess,
	},
	Response: "bool",
	Errors: []errors.Error{
		errors.Timeout,
		errors.InvalidResponse,
	},
}
