package structs

var Task = Record{
	Name: "task",

	Fields: []Field{
		{
			Name:        "task",
			Type:        TaskType{},
			Description: "predefined task type",
		},
		{
			Name:        "door",
			Type:        Uint8{},
			Description: "door ID [1..4] for the task action",
		},
		{
			Name:        "start date",
			Type:        DateOnly{},
			Description: "date from which the task is enabled (inclusive)",
		},
		{
			Name:        "end date",
			Type:        DateOnly{},
			Description: "date after which the task is no longer enabled",
		},
		{
			Name:        "weekdays",
			Type:        Weekdays{},
			Description: "list of weekdays on which the profile is active",
		},
		{
			Name:        "start time",
			Type:        HHmm{},
			Description: "time at which task is scheduled",
		},
		{
			Name:        "more cards",
			Type:        Uint8{},
			Description: "number of additional cards allowed for the MORE CARDS task",
		},
	},
}
