package args

type Arg struct {
	Name        string
	Type        string
	Description string
}

var Controller = Arg{
	Name:        "controller",
	Type:        "TController",
	Description: "controller serial number or Controller struct",
}

var Address = Arg{
	Name:        "address",
	Type:        "IPv4Addr",
	Description: "controller IPv4 address",
}

var Netmask = Arg{
	Name:        "netmask",
	Type:        "IPv4Addr",
	Description: "controller IPv4 subnet mask",
}

var Gateway = Arg{
	Name:        "gateway",
	Type:        "IPv4Addr",
	Description: "network gateway IPv4 address",
}

var DateTime = Arg{
	Name:        "datetime",
	Type:        "datetime",
	Description: "date/time (yyyy-mm-dd HH:MM)",
}

var ListenerAddrPort = Arg{
	Name:        "listener",
	Type:        "IPv4AddrPort",
	Description: "event listener IPv4 address:port",
}

var Interval = Arg{
	Name:        "interval",
	Type:        "uint8",
	Description: "auto-send interval (seconds, 0 for no auto-send)",
}

var Door = Arg{
	Name:        "door",
	Type:        "uint8",
	Description: "door ID [1..4]",
}

var Mode = Arg{
	Name:        "mode",
	Type:        "DoorControlMode",
	Description: "door control mode (controlled, normally open or normally closed)",
}

var Delay = Arg{
	Name:        "delay",
	Type:        "uint8",
	Description: "door open delay (seconds)",
}

var Passcodes = Arg{
	Name:        "passcodes",
	Type:        "[]uint32",
	Description: "list of passcodes, where a valid passcode is [0..999999]",
}

var Card = Arg{
	Name:        "card",
	Type:        "CardRecord",
	Description: "card start/end dates, access permissions, PIN and first-card privileges",
}

var CardNumber = Arg{
	Name:        "card number",
	Type:        "uint32",
	Description: "card number",
}

var CardIndex = Arg{
	Name:        "card index",
	Type:        "uint32",
	Description: "index of card record",
}

var EventIndex = Arg{
	Name:        "event index",
	Type:        "uint32",
	Description: "index of event",
}

var EnableSpecialEvents = Arg{
	Name:        "enable",
	Type:        "bool",
	Description: "enables/disables logging of additional events",
}

var ProfileID = Arg{
	Name:        "time profile ID [2..254]",
	Type:        "uint8",
	Description: "ID of time profile [2..254] (0 is reserved for 'no access', 1 is reserved for '24/7 access', 255 is reserved for system use)",
}

var TimeProfile = Arg{
	Name:        "time profile",
	Type:        "TimeProfile",
	Description: "time profile start/end dates, weekdays and time segments",
}

var Task = Arg{
	Name:        "task",
	Type:        "Task",
	Description: "scheduled task type, door, start/end dates, weekdays and scheduled time",
}

var Keypads = Arg{
	Name:        "keypads",
	Type:        "Keypads",
	Description: "list of doors [1..4] for which keypads should be activated. Any keypads not listed are deactivated.",
}

var Interlock = Arg{
	Name:        "interlock",
	Type:        "Interlock",
	Description: "interlock mode (no interlock, doors 1&2, doors 3&4, doors 1&2 and doors 3&4, doors 1&2&3 or doors 1&2&3&4).",
}

var RemoteAccess = Arg{
	Name:        "interlock",
	Type:        "bool",
	Description: "enables/disables remote access control.",
}

var AntiPassback = Arg{
	Name:        "antipassback",
	Type:        "antipassback",
	Description: "anti-passback mode (none, readers 1&2;3&4, readers (1,3)&(2,4), readers 1&(2,3), readers 1&(2,3,4).",
}

var FirstCard = Arg{
	Name:        "firstcard",
	Type:        "FirstCard",
	Description: "first-card configuration for a door (start/end time, active/inactive modes and weekdays).",
}
