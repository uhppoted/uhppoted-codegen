package structs

var DoorRecord = Record{
	Name: "door record",

	Fields: []Field{
		{
			Name:        "door",
			Type:        Uint8{},
			Description: "door ID [1..4]",
		},
		{
			Name:        "mode",
			Type:        DoorControlMode{},
			Description: "'controlled', 'normally open' or 'normally closed'",
		},
		{
			Name:        "delay",
			Type:        Uint8{},
			Description: "delay (seconds) door remains unlocked",
		},
	},
}
