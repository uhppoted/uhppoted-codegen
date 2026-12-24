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
			Type:        ListOfDoors{},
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

var DoorState = Record{
	Name: "door state",

	Fields: []Field{
		{
			Name:        "open",
			Type:        Bool{},
			Description: "true if the door is open",
		},
		{
			Name:        "unlocked",
			Type:        Bool{},
			Description: "true if the door is unlocked",
		},
		{
			Name:        "button",
			Type:        Bool{},
			Description: "true if the pushbutton for the door is pressed",
		},
	},
}

var AlarmsRecord = Record{
	Name: "alarms",

	Fields: []Field{
		{
			Name:        "flags",
			Type:        BitSet{},
			Description: "bitset of active alarms",
		},
		{
			Name:        "fire",
			Type:        Bool{},
			Description: "true if the fire alarm is active",
		},
		{
			Name:        "lock forced",
			Type:        Bool{},
			Description: "true if a door lock has been forced",
		},
	},
}
