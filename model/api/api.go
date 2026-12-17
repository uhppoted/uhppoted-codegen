package api

import (
	"codeberg.org/uhppoted/uhppoted-codegen/model/api/args"
	"codeberg.org/uhppoted/uhppoted-codegen/model/api/errors"
)

type Function struct {
	Name        string
	Description []string
	Args        []args.Arg
	Response    any
	Errors      []errors.Error
}

