package structs

var CardRecord = Record{
	Name: "card record",

	Fields: []Field{
		{
			Name:        "card number",
			Type:        Uint32{},
			Description: "card number",
		},
		{
			Name:        "start date",
			Type:        DateOnly{},
			Description: "date from which the card is active (inclusive)",
		},
		{
			Name:        "end date",
			Type:        DateOnly{},
			Description: "date until which the card is active (inclusive)",
		},
		{
			Name:        "permissions",
			Type:        Permissions{},
			Description: "access permissions",
		},
		{
			Name:        "PIN",
			Type:        Uint32{},
			Description: "reader PIN code [0..999999] (0 is 'none')",
		},
		{
			Name:        "firstcard",
			Type:        FirstCardPrivileges{},
			Description: "doors for which the card has first-card privileges",
		},
	},
}
