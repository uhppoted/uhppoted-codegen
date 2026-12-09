package args

type Arg struct {
	Name        string
	Type        string
	Description string
}

var Controller = Arg{
	Name:        "controller",
	Type:        "TController",
	Description: "controller serial number or Controller struct.",
}
