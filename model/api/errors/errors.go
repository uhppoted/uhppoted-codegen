package errors

type Error struct {
	Name        string
	Description string
}

var Timeout = Error{
	Name:        "timeout",
	Description: "no response from controller",
}

var InvalidResponse = Error{
	Name:        "invalid response",
	Description: "invalid response to request",
}

var InvalidDoorControlMode = Error{
	Name:        "invalid door control mode",
	Description: "set-door allows only controlled, normally open or normally closed",
}
