package main

import (
	"cmp"
	"fmt"
	"net/url"
	"strconv"
	"time"
)

// option is one calendar a picker offers, capped at the access Google's role
// allows: owner and writer may write, reader may only read.
type option struct {
	googleID, name string
	primary        bool
	max            access
	current        access
}

// picker is one set of calendar choices shown to one browser session. Its
// token binds a submission to exactly these options, so a form from an older
// picker or another grant is refused.
type picker struct {
	session string
	token   string
	expires time.Time
	options []option
	more    bool   // the account has calendars beyond these
	base    *grant // the grant being edited, nil during consent
}

// newPicker offers opts with base's choices preselected, or none.
func newPicker(sid string, opts []option, more bool, base *grant, now time.Time) *picker {
	current := map[string]access{}
	if base != nil {
		for _, s := range base.Calendars {
			current[s.GoogleID] = s.Access
		}
	}
	for i, o := range opts {
		a := cmp.Or(current[o.googleID], accessOff)
		if a == accessWrite && o.max != accessWrite {
			a = accessRead
		}
		opts[i].current = a
	}
	return &picker{session: sid, token: randomToken(), expires: now.Add(pendingFor), options: opts, more: more, base: base}
}

func field(i int) string { return "c" + strconv.Itoa(i) }

// choices reads a submitted picker form: one answer for every option, within
// its role, and no other field besides the CSRF and picker tokens.
func (p *picker) choices(form url.Values) ([]selection, bool) {
	if len(form) != len(p.options)+2 {
		return nil, false
	}
	sel := []selection{}
	for i, o := range p.options {
		v := form[field(i)]
		if len(v) != 1 {
			return nil, false
		}
		switch a := access(v[0]); {
		case a == accessOff:
		case a == accessRead || (a == accessWrite && o.max == accessWrite):
			sel = append(sel, selection{GoogleID: o.googleID, Name: o.name, Access: a})
		default:
			return nil, false
		}
	}
	return sel, true
}

type pageOption struct {
	Field, Label, Detail string
	Writable             bool
	Current              access
}

func calendarLabel(name string) string { return cmp.Or(name, "Untitled calendar") }

// view numbers calendars that share a name, so each choice is distinct.
func (p *picker) view() []pageOption {
	count := map[string]int{}
	for _, o := range p.options {
		count[calendarLabel(o.name)]++
	}
	seen := map[string]int{}
	out := make([]pageOption, len(p.options))
	for i, o := range p.options {
		l := calendarLabel(o.name)
		if n := count[l]; n > 1 {
			seen[l]++
			l = fmt.Sprintf("%s (%d of %d)", l, seen[l], n)
		}
		detail := "You can view this calendar but not edit it."
		if o.max == accessWrite {
			detail = "You can edit this calendar."
		}
		if o.primary {
			detail = "Your primary calendar. " + detail
		}
		out[i] = pageOption{Field: field(i), Label: l, Detail: detail, Writable: o.max == accessWrite, Current: o.current}
	}
	return out
}
