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
	Description: "auto-send interval (seconds)",
}
