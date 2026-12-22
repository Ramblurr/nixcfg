package connector

import (
	"bufio"
	"context"
	"encoding/json"
	"errors"
	"net"
	"regexp"
	"time"
)

const maxAnswer = 16 << 10

type authorizeRequest struct {
	Op         string     `json:"op"`
	Operation  string     `json:"operation"`
	Access     string     `json:"access"`
	Definition definition `json:"definition"`
	Member     string     `json:"member"`
	AccountID  string     `json:"accountId"`
	CalendarID *string    `json:"calendarId"`
	Setup      *string    `json:"setup"`
}

type answer struct {
	Decision string  `json:"decision"`
	Bearer   *string `json:"bearer"`
	Resource *string `json:"resource"`
	Reason   string  `json:"reason"`
}

// grant is a usable allow: the bearer for this one request and the Google
// calendar ID behind the call's opaque ID, empty on setup.
type grant struct {
	bearer   string
	resource string
}

var (
	denyReasonRE = regexp.MustCompile(`^[a-z_]{1,32}$`)
	errUnusable  = errors.New("unusable broker answer")
)

func (c *call) authorizeRequest() authorizeRequest {
	r := authorizeRequest{
		Op: "connector-authorize", Operation: c.op.name, Access: c.op.access,
		Definition: c.definition, Member: c.member, AccountID: c.account,
	}
	if c.op.setup() {
		r.Setup = &c.setup
	} else {
		r.CalendarID = &c.calendar
	}
	return r
}

// authorize asks the broker about c on a fresh connection to socket. It
// returns a grant, or the broker's deny reason. An error means no complete
// validated answer arrived within the monotonic dial-to-answer budget; it
// never quotes the answer.
func authorize(ctx context.Context, socket string, timeout time.Duration, c *call, now func() time.Time) (grant, string, error) {
	if now == nil {
		now = time.Now
	}
	if timeout <= 0 || ctx.Err() != nil {
		return grant{}, "", errUnusable
	}
	start := now()
	deadline := start.Add(timeout)
	if pd, ok := ctx.Deadline(); ok && pd.Before(deadline) {
		deadline = pd
	}
	if !start.Before(deadline) {
		return grant{}, "", errUnusable
	}
	ctx, cancel := context.WithDeadline(ctx, deadline)
	defer cancel()
	conn, err := (&net.Dialer{}).DialContext(ctx, "unix", socket)
	if err != nil {
		return grant{}, "", err
	}
	defer conn.Close()
	stop := context.AfterFunc(ctx, func() { _ = conn.Close() })
	defer stop()
	if err := conn.SetDeadline(deadline); err != nil {
		return grant{}, "", err
	}
	line, err := json.Marshal(c.authorizeRequest())
	if err != nil {
		return grant{}, "", err
	}
	if _, err := conn.Write(append(line, '\n')); err != nil {
		return grant{}, "", err
	}
	raw, err := bufio.NewReaderSize(conn, maxAnswer).ReadSlice('\n')
	if err != nil {
		return grant{}, "", errUnusable
	}
	g, deny, err := parseAnswer(raw, c)
	if err != nil {
		return grant{}, "", err
	}
	if !now().Before(deadline) || ctx.Err() != nil {
		return grant{}, "", errUnusable
	}
	return g, deny, nil
}

func parseAnswer(raw []byte, c *call) (grant, string, error) {
	if len(raw) == 0 || raw[len(raw)-1] != '\n' {
		return grant{}, "", errUnusable
	}
	var a answer
	if json.Unmarshal(raw, &a) != nil {
		return grant{}, "", errUnusable
	}
	switch a.Decision {
	case "allow":
		if a.Bearer == nil || !text(*a.Bearer, 1, 4096) {
			return grant{}, "", errUnusable
		}
		g := grant{bearer: *a.Bearer}
		switch {
		case c.op.setup() && a.Resource == nil:
		case !c.op.setup() && a.Resource != nil && text(*a.Resource, 1, 1024):
			g.resource = *a.Resource
		default:
			return grant{}, "", errUnusable
		}
		return g, "", nil
	case "deny":
		if denyReasonRE.MatchString(a.Reason) {
			return grant{}, a.Reason, nil
		}
	}
	return grant{}, "", errUnusable
}
