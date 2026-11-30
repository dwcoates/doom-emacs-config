package main

import (
	"errors"
	"strings"
)

// repeatedFlag collects every value of a flag given more than once, in order,
// refusing a blank one as "an empty <noun>".
type repeatedFlag struct {
	values *[]string
	noun   string
}

func (f repeatedFlag) String() string { return "" }
func (f repeatedFlag) Set(value string) error {
	if strings.TrimSpace(value) == "" {
		return errors.New("an empty " + f.noun)
	}
	*f.values = append(*f.values, value)
	return nil
}

// orderedFlag records each use of one of several flags, in the order they
// were named on the command line, so flags that go in pairs (-relabel URL
// -to LABEL) keep each pair together however many are named.
type orderedFlag struct {
	uses *[]flagUse
	name string
	noun string
}

// flagUse is one use of an orderedFlag.
type flagUse struct {
	name, value string
}

func (f orderedFlag) String() string { return "" }
func (f orderedFlag) Set(value string) error {
	if strings.TrimSpace(value) == "" {
		return errors.New("an empty " + f.noun)
	}
	*f.uses = append(*f.uses, flagUse{name: f.name, value: value})
	return nil
}
