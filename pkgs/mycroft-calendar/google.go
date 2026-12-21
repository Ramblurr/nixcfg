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
)

// errInvalidGrant means Google no longer accepts the refresh token.
var errInvalidGrant = errors.New("invalid grant")

type calendar struct{ id, name string }

func challengeFor(verifier string) string {
	sum := sha256.Sum256([]byte(verifier))
	return base64.RawURLEncoding.EncodeToString(sum[:])
}

func (b *broker) authURL(state, verifier string) string {
	scope := scopeCalendar
	if !b.browserOnly() {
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
		(!b.browserOnly() && !slices.Contains(scopes, scopeEvents)) || !slices.Contains(scopes, scopeCalendar) {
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

func (b *broker) writableCalendars(ctx context.Context, access string) ([]calendar, error) {
	q := url.Values{"minAccessRole": {"writer"}, "maxResults": {"250"}}
	status, body, err := b.send(ctx, http.MethodGet, b.cfg.google.api+"/users/me/calendarList?"+q.Encode(), bearer(access), nil)
	if err != nil {
		return nil, err
	}
	var list struct {
		Items []struct {
			ID              string `json:"id"`
			Summary         string `json:"summary"`
			SummaryOverride string `json:"summaryOverride"`
		} `json:"items"`
	}
	if status != http.StatusOK || json.Unmarshal(body, &list) != nil {
		return nil, errors.New("calendar list")
	}
	var cals []calendar
	for _, it := range list.Items {
		if it.ID == "" {
			continue
		}
		name := cmp.Or(it.SummaryOverride, it.Summary, it.ID)
		cals = append(cals, calendar{id: it.ID, name: name})
	}
	return cals, nil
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

// calendarCall sends one Calendar API request for the granted calendar.
// path is relative to its events collection.
func (b *broker) calendarCall(ctx context.Context, method, path string, query url.Values, etag string, payload any, out any) error {
	access, cal, err := b.accessToken(ctx)
	if err != nil {
		return err
	}
	target := b.cfg.google.api + "/calendars/" + url.PathEscape(cal) + "/events" + path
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
