package structs

var ControllerRecordList = []Record{}

var ControllerRecord = Record{
	Name: "controller record",

	Fields: []Field{
		{
			Name:        "controller",
			Type:        Uint32{},
			Description: "controller serial number",
		},
		{
			Name:        "address",
			Type:        IPv4Addr{},
			Description: "controller IPv4 network address",
		},
		{
			Name:        "subnet mask",
			Type:        IPv4Addr{},
			Description: "controller IPv4 subnet mask",
		},
		{
			Name:        "gateway",
			Type:        IPv4Addr{},
			Description: "network gateway IPv4 address",
		},
		{
			Name:        "MAC",
			Type:        MACAddr{},
			Description: "controller MAC address (e.g. 52:fd:fc:07:21:82)",
		},
		{
			Name:        "version",
			Type:        String{},
			Description: "firmware version (e.g. v6.62)",
		},
		{
			Name:        "date",
			Type:        DateOnly{},
			Description: "firmware release date (e.g. 2020-03-12)",
		},
	},
}

var C201020304 = Record{
	Name: "201020304",

	Fields: []Field{
		{Name: "controller", Type: Uint32{}, Value: 201020304},
		{Name: "address", Type: IPv4Addr{}, Value: "192.168.1.101"},
		{Name: "subnet mask", Type: IPv4Addr{}, Value: "255.255.255.0"},
		{Name: "gateway", Type: IPv4Addr{}, Value: "192.168.1.1"},
		{Name: "MAC", Type: MACAddr{}, Value: "52:fd:fc:07:21:82"},
		{Name: "version", Type: String{}, Value: "v6.62"},
		{Name: "date", Type: DateOnly{}, Value: "2020-01-01"},
	},
}
