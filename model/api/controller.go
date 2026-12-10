package api

type Record struct {
	Name   Name    `json:"name"`
	Fields []Field `json:"fields"`
}

type Name string

type Field struct {
	Name  string
	Type  any
	Value any
}

type Uint32 struct{}
type IPv4Addr struct{}
type MACAddr struct{}
type String struct{}
type DateOnly struct{}
type Value any

var ControllerRecordList = []Record{}

var ControllerRecord = Record{
	Name: "controller record",

	Fields: []Field{
		{Name: "controller", Type: Uint32{}},
		{Name: "address", Type: IPv4Addr{}},
		{Name: "subnet mask", Type: IPv4Addr{}},
		{Name: "gateway", Type: IPv4Addr{}},
		{Name: "MAC", Type: MACAddr{}},
		{Name: "version", Type: String{}},
		{Name: "date", Type: DateOnly{}},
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
