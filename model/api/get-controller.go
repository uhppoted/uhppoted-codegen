package api

import (
	"codeberg.org/uhppoted/uhppoted-codegen/model/api/args"
)

var GetController = Function{
	Name: "get controller",
	Description: []string{
		"Retrieves the controller information for a single UHPPOTE controller.",
	},
	Args: []args.Arg{
		args.Controller,
	},
	Response: "ControllerRecord",
}
