package structs

var TimeProfile = Record{
	Name: "time profile",

	Fields: []Field{
		{
			Name:        "profile ID",
			Type:        Uint8{},
			Description: "time profile ID [2..254]",
		},
		{
			Name:        "start date",
			Type:        DateOnly{},
			Description: "date from which the profile is active (inclusive)",
		},
		{
			Name:        "end date",
			Type:        DateOnly{},
			Description: "date after which the profile is no longer active",
		},
		{
			Name:        "weekdays",
			Type:        Weekdays{},
			Description: "list of weekdays on which the profile is active",
		},
		{
			Name:        "segments",
			Type:        TimeSegments{},
			Description: "up to 3 time segments during which the profile is active",
		},
		{
			Name:        "linked profile",
			Type:        Uint8{},
			Description: "profile ID of profile used to extend the list of time segments (0 for none)",
		},
	},
}

var TimeSegment = Record{
	Name: "time segment",

	Fields: []Field{
		{
			Name:        "start time",
			Type:        HHmm{},
			Description: "start time from which segment is valid (inclusive)",
		},
		{
			Name:        "end time",
			Type:        HHmm{},
			Description: "time after which the segment is no longer valid",
		},
	},
}
