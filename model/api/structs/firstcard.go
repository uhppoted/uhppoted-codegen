package structs

var FirstCard = Record{
	Name: "firstcard",

	Fields: []Field{
		{
			Name:        "start time",
			Type:        HHmm{},
			Description: "time from which a first-card swipe is valid",
		},
		{
			Name:        "end time",
			Type:        HHmm{},
			Description: "time after which a first-card swipe is no longer valid",
		},
		{
			Name:        "active mode",
			Type:        DoorControlMode{},
			Description: "door control mode after first-card swipe",
		},
		{
			Name:        "inactive mode",
			Type:        DoorControlMode{},
			Description: "door control mode when waiting for a first-card swipe",
		},
		{
			Name:        "weekdays",
			Type:        Weekdays{},
			Description: "list of weekdays on which the profile is active",
		},
	},
}
