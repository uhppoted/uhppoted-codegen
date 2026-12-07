package api

type Function struct {
	Name        string
	Description []string
	Args        []Arg
	Response    any
}

type Arg struct{}
type List struct {
}

var FindControllers = Function{
	Name: "find controllers",
	Description: []string{
		"Retrieves a list of all UHPPOTE controllers accessible via UDP broadcast on the local LAN.",
		"The returned list contains all controllers that replied within the timeout and may be empty.",
	},
	Args:     []Arg{},
	Response: List{}, // of ControllerRecord
}
