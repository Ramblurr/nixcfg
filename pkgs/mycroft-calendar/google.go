package main

import (
	"bytes"
	"cmp"
	"context"
	"crypto/sha256"
	"encoding/base64"
	"encoding/json"
	"errors"
	"io"
	"net/http"
	"net/url"
	"slices"
	"strings"
	"time"
)

const (
	scopeEvents   = "https://www.googleapis.com/auth/calendar.events"
	scopeCalendar = "https://www.googleapis.com/auth/calendar.calendarlist.readonly"
	maxUpstream   = 4 << 20
	maxCalendars  = 500 // offered in one picker
	maxName       = 256 // runes of a calendar name
)

// errInvalidGrant means Google no longer accepts the refresh token.
var errInvalidGrant = errors.New("invalid grant")

func challengeFor(verifier string) string {
	sum := sha256.Sum256([]byte(verifier))
	return base64.RawURLEncoding.EncodeToString(sum[:])
}

func (b *broker) authURL(state, verifier string) string {
	scope := scopeCalendar
	if b.needsEvents() {
		scope = scopeEvents + " " + scope
	}
	q := url.Values{
		"response_type":         {"code"},
		"client_id":             {b.cfg.client.id},
		"redirect_uri":          {b.cfg.client.redirect},
		"scope":                 {scope},
		"state":                 {state},
		"code_challenge":        {challengeFor(verifier)},
		"code_challenge_method": {"S256"},
		"access_type":           {"offline"},
		"prompt":                {"consent"},
	}
	return b.cfg.google.auth + "?" + q.Encode()
}

type tokenResponse struct {
	AccessToken  string `json:"access_token"`
	RefreshToken string `json:"refresh_token"`
	ExpiresIn    int    `json:"expires_in"`
	Scope        string `json:"scope"`
	Error        string `json:"error"`
}

func (b *broker) tokenRequest(ctx context.Context, form url.Values) (tokenResponse, int, error) {
	var tr tokenResponse
	form.Set("client_id", b.cfg.client.id)
	form.Set("client_secret", b.cfg.client.secret)
	status, body, err := b.send(ctx, http.MethodPost, b.cfg.google.token, formHeader(), strings.NewReader(form.Encode()))
	if err != nil {
		return tr, 0, err
	}
	if json.Unmarshal(body, &tr) != nil {
		return tr, status, errors.New("token response")
	}
	return tr, status, nil
}

// exchange checks the scopes required by this connection.
func (b *broker) exchange(ctx context.Context, code, verifier string) (tokenResponse, error) {
	tr, status, err := b.tokenRequest(ctx, url.Values{
		"grant_type":    {"authorization_code"},
		"code":          {code},
		"code_verifier": {verifier},
		"redirect_uri":  {b.cfg.client.redirect},
	})
	if err != nil {
		return tr, err
	}
	scopes := strings.Fields(tr.Scope)
	if status != http.StatusOK || tr.AccessToken == "" || tr.RefreshToken == "" ||
		(b.needsEvents() && !slices.Contains(scopes, scopeEvents)) || !slices.Contains(scopes, scopeCalendar) {
		return tr, errors.New("token exchange")
	}
	return tr, nil
}

func (b *broker) refresh(ctx context.Context, refreshToken string) (string, time.Duration, error) {
	tr, status, err := b.tokenRequest(ctx, url.Values{
		"grant_type":    {"refresh_token"},
		"refresh_token": {refreshToken},
	})
	switch {
	case err != nil:
		return "", 0, err
	case status == http.StatusBadRequest && tr.Error == "invalid_grant":
		return "", 0, errInvalidGrant
	case status != http.StatusOK || tr.AccessToken == "":
		return "", 0, errors.New("refresh")
	}
	return tr.AccessToken, time.Duration(tr.ExpiresIn) * time.Second, nil
}

// revoke asks Google to drop a token. A token Google already rejects counts
// as revoked.
func (b *broker) revoke(ctx context.Context, token string) error {
	form := url.Values{"token": {token}}
	status, _, err := b.send(ctx, http.MethodPost, b.cfg.google.revoke, formHeader(), strings.NewReader(form.Encode()))
	if err != nil {
		return err
	}
	if status != http.StatusOK && status != http.StatusBadRequest {
		return errors.New("revoke")
	}
	return nil
}

// calendarList returns the calendars whose events the member may at least
// read, primary first, and whether the account has more than maxCalendars.
func (b *broker) calendarList(ctx context.Context, token string) ([]option, bool, error) {
	q := url.Values{"minAccessRole": {"reader"}, "maxResults": {"250"}}
	var opts []option
	for range 20 {
		status, body, err := b.send(ctx, http.MethodGet, b.cfg.google.api+"/users/me/calendarList?"+q.Encode(), bearer(token), nil)
		if err != nil {
			return nil, false, err
		}
		if status == http.StatusUnauthorized {
			b.dropAccess(token)
		}
		var page struct {
			Items []struct {
				ID              string `json:"id"`
				Summary         string `json:"summary"`
				SummaryOverride string `json:"summaryOverride"`
				AccessRole      string `json:"accessRole"`
				Primary         bool   `json:"primary"`
			} `json:"items"`
			NextPageToken string `json:"nextPageToken"`
		}
		if status != http.StatusOK || json.Unmarshal(body, &page) != nil {
			return nil, false, errors.New("calendar list")
		}
		for _, it := range page.Items {
			var max access
			switch it.AccessRole {
			case "owner", "writer":
				max = accessWrite
			case "reader":
				max = accessRead
			}
			if it.ID == "" || max == "" {
				continue
			}
			if len(opts) == maxCalendars {
				return sortOptions(opts), true, nil
			}
			name := cmp.Or(it.SummaryOverride, it.Summary)
			if name == it.ID {
				name = ""
			}
			if r := []rune(name); len(r) > maxName {
				name = string(r[:maxName])
			}
			opts = append(opts, option{googleID: it.ID, name: name, primary: it.Primary, max: max})
		}
		if page.NextPageToken == "" {
			return sortOptions(opts), false, nil
		}
		q.Set("pageToken", page.NextPageToken)
	}
	return sortOptions(opts), true, nil
}

func sortOptions(opts []option) []option {
	slices.SortStableFunc(opts, func(a, b option) int {
		if a.primary != b.primary {
			if a.primary {
				return -1
			}
			return 1
		}
		return cmp.Or(strings.Compare(strings.ToLower(a.name), strings.ToLower(b.name)),
			strings.Compare(a.name, b.name), strings.Compare(a.googleID, b.googleID))
	})
	return opts
}

// send performs one upstream request with a bounded response body. Errors
// never carry upstream detail.
func (b *broker) send(ctx context.Context, method, target string, header http.Header, body io.Reader) (int, []byte, error) {
	req, err := http.NewRequestWithContext(ctx, method, target, body)
	if err != nil {
		return 0, nil, errors.New("request")
	}
	if header != nil {
		req.Header = header
	}
	req.Header.Set("Accept", "application/json")
	resp, err := b.cfg.http.Do(req)
	if err != nil {
		return 0, nil, errors.New("transport")
	}
	defer resp.Body.Close()
	data, err := io.ReadAll(io.LimitReader(resp.Body, maxUpstream+1))
	if err != nil || len(data) > maxUpstream {
		return 0, nil, errors.New("response")
	}
	return resp.StatusCode, data, nil
}

func formHeader() http.Header {
	return http.Header{"Content-Type": {"application/x-www-form-urlencoded"}}
}

func bearer(access string) http.Header {
	return http.Header{"Authorization": {"Bearer " + access}}
}

// calendarCall sends one Calendar API request for one of g's calendars.
// path is relative to its events collection.
func (b *broker) calendarCall(ctx context.Context, g *grant, googleID, method, path string, query url.Values, etag string, payload any, out any) error {
	access, err := b.accessToken(ctx, g)
	if err != nil {
		return err
	}
	target := b.cfg.google.api + "/calendars/" + url.PathEscape(googleID) + "/events" + path
	if len(query) > 0 {
		target += "?" + query.Encode()
	}
	header := bearer(access)
	var body io.Reader
	if payload != nil {
		raw, err := json.Marshal(payload)
		if err != nil {
			return errInvalid
		}
		body = bytes.NewReader(raw)
		header.Set("Content-Type", "application/json")
	}
	if etag != "" {
		header.Set("If-Match", etag)
	}
	status, data, err := b.send(ctx, method, target, header, body)
	switch {
	case err != nil:
		return errUnavailable
	case status >= 200 && status < 300:
		if out != nil && json.Unmarshal(data, out) != nil {
			return errUnavailable
		}
		return nil
	case status == http.StatusBadRequest:
		return errInvalid
	case status == http.StatusUnauthorized:
		b.dropAccess(access)
		return errUnavailable
	case status == http.StatusForbidden:
		return errForbidden
	case status == http.StatusNotFound || status == http.StatusGone:
		return errNotFound
	case status == http.StatusConflict || status == http.StatusPreconditionFailed:
		return errConflict
	default:
		return errUnavailable
	}
}
