package structs

var EventRecord = Record{
	Name: "event record",

	Fields: []Field{
		{
			Name:        "controller",
			Type:        Uint32{},
			Description: "controller serial number",
		},
		{
			Name:        "index",
			Type:        Uint32{},
			Description: "event ID",
		},
		{
			Name:        "event",
			Type:        EventType{},
			Description: "event type",
		},
		{
			Name:        "timestamp",
			Type:        DateTime{},
			Description: "time of occurrence",
		},
		{
			Name:        "door",
			Type:        Uint8{},
			Description: "door ID [1..4]",
		},
		{
			Name:        "direction",
			Type:        Direction{},
			Description: "IN or OUT (for 'swipe' and 'access' events)",
		},
		{
			Name:        "card",
			Type:        Uint32{},
			Description: "card number (for 'swipe' and 'access' events)",
		},
		{
			Name:        "granted",
			Type:        Bool{},
			Description: "access granted (for 'swipe' and 'access' events)",
		},
		{
			Name:        "reason",
			Type:        EventReason{},
			Description: "extended event type",
		},
	},
}
