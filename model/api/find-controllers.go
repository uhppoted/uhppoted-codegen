package api

import (
	"codeberg.org/uhppoted/uhppoted-codegen/model/api/args"
)

var FindControllers = Function{
	Name: "find controllers",
	Description: []string{
		"Retrieves a list of all UHPPOTE controllers accessible via UDP broadcast on the local LAN.",
		"The returned list contains all controllers that replied within the time limit and may be empty.",
	},
	Args:     []args.Arg{},
	Response: List{}, // of ControllerRecord
}
