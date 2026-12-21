package structs

type Record struct {
	Name   Name    `json:"name"`
	Fields []Field `json:"fields"`
}

type IType interface {
	String() string
}

type Name string

type Field struct {
	Name        string
	Type        IType
	Description string
	Value       any
}

type Uint32 struct{}
type IPv4Addr struct{}
type MACAddr struct{}
type String struct{}
type DateOnly struct{}
type Value any

func (v Uint32) String() string {
	return "uint32"
}

func (v IPv4Addr) String() string {
	return "IPv4Addr"
}

func (v MACAddr) String() string {
	return "MACAddr"
}

func (v String) String() string {
	return "string"
}

func (v DateOnly) String() string {
	return "date"
}
