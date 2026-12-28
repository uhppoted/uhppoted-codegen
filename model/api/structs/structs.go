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

type Bool struct{}
type Uint8 struct{}
type Uint32 struct{}
type IPv4Addr struct{}
type MACAddr struct{}
type String struct{}
type DateOnly struct{}
type DateTime struct{}
type HHmm struct{}
type ListOfDoors struct{}
type Alarms struct{}
type OptionalEvent struct{}
type Permissions struct{}
type FirstCardPrivileges struct{}
type EventType struct{}
type EventReason struct{}
type Direction struct{}
type DoorControlMode struct{}
type BitSet struct{}
type Weekdays struct{}
type TimeSegments struct{}
type TaskType struct{}

type Value any

func (v Bool) String() string {
	return "bool"
}

func (v Uint8) String() string {
	return "uint8"
}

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

func (v DateTime) String() string {
	return "datetime"
}

func (v HHmm) String() string {
	return "HHmm"
}

func (v ListOfDoors) String() string {
	return "doors"
}

func (v Alarms) String() string {
	return "alarms"
}

func (v OptionalEvent) String() string {
	return "optional<Event>"
}

func (v Permissions) String() string {
	return "permissions"
}

func (v FirstCardPrivileges) String() string {
	return "firstcard"
}

func (v EventType) String() string {
	return "event"
}

func (v EventReason) String() string {
	return "reason"
}

func (v Direction) String() string {
	return "direction"
}

func (v DoorControlMode) String() string {
	return "mode"
}

func (v BitSet) String() string {
	return "bitset"
}

func (v Weekdays) String() string {
	return "weekdays"
}

func (v TimeSegments) String() string {
	return "segments"
}

func (v TaskType) String() string {
	return "task type"
}
