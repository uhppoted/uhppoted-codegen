package structs

var StatusRecord = Record{
	Name: "status record",

	Fields: []Field{
		{
			Name:        "system datetime",
			Type:        DateTime{},
			Description: "current controller date/time",
		},
		{
			Name:        "system error",
			Type:        Uint8{},
			Description: "controller system error code (0 if none)",
		},
		{
			Name:        "system info",
			Type:        Uint8{},
			Description: "(no idea)",
		},
		{
			Name:        "doors",
			Type:        Doors{},
			Description: "door states (open/closed, locked/unlocked, button pressed)",
		},
		{
			Name:        "alarms",
			Type:        Alarms{},
			Description: "active alarms",
		},
		{
			Name:        "event",
			Type:        OptionalEvent{},
			Description: "most recent event (if any)",
		},
	},
}
