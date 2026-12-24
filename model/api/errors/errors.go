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

var CardNotFound = Error{
	Name:        "card not found",
	Description: "no card record for the card number/index",
}

var CardDeleted = Error{
	Name:        "card deleted",
	Description: "card record at the index has been deleted",
}

var EventNotFound = Error{
	Name:        "event not found",
	Description: "no event record exists for the index",
}

var EventOverwritten = Error{
	Name:        "event overwritten",
	Description: "the event record at the index has been overwritten by a later event",
}

var TimeProfileNotFound = Error{
	Name:        "time profile not found",
	Description: "no time profile exists for the ID",
}
