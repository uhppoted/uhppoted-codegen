package api

import (
	"codeberg.org/uhppoted/uhppoted-codegen/model/api/args"
)

type Function struct {
	Name        string
	Description []string
	Args        []args.Arg
	Response    any
}

type List struct {
}
