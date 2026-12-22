package persistentwifi

import (
	"context"
	"errors"
	"testing"
)

func TestParseMode(t *testing.T) {
	cases := []struct {
		name       string
		out        string
		on, wantOK bool
	}{
		{name: "sleep disabled is on", out: pmsetOn, on: true, wantOK: true},
		{name: "sleep enabled is off", out: pmsetOff, on: false, wantOK: true},
		{name: "no SleepDisabled line is unreadable", out: "Currently in use:\n standby 1\n", wantOK: false},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Act.
			on, ok := parseMode(tc.out)

			// Assert.
			if on != tc.on || ok != tc.wantOK {
				t.Fatalf("parseMode() = (%v, %v), want (%v, %v)", on, ok, tc.on, tc.wantOK)
			}
		})
	}
}

func TestWifiInterface(t *testing.T) {
	cases := []struct {
		name string
		out  string
		want string
	}{
		{name: "the device after the Wi-Fi port", out: ports, want: "en0"},
		{name: "no Wi-Fi port is no device", out: noWifi, want: ""},
		{name: "a Wi-Fi port with no device line is no device", out: "Hardware Port: Wi-Fi\n\nHardware Port: Ethernet\nDevice: en5\n", want: ""},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Act.
			got := wifiInterface(tc.out)

			// Assert.
			if got != tc.want {
				t.Fatalf("wifiInterface() = %q, want %q", got, tc.want)
			}
		})
	}
}

func TestParseSummary(t *testing.T) {
	cases := []struct {
		name string
		out  string
		want link
	}{
		{name: "an active link with a name", out: summary(true, "Home"), want: link{joined: true, name: "Home"}},
		{name: "a withheld name is joined without one", out: summary(true, redactedName), want: link{joined: true}},
		{name: "an inactive link is not joined and carries no name", out: summary(false, "Home"), want: link{}},
		{name: "a nested SSID key is not the network's name", out: summary(true, ""), want: link{joined: true}},
		{name: "no link status is not joined", out: "<dictionary> {\n  SSID : Home\n}\n", want: link{}},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Act.
			got := parseSummary(tc.out)

			// Assert.
			if got != tc.want {
				t.Fatalf("parseSummary() = %+v, want %+v", got, tc.want)
			}
		})
	}
}

func TestReadRadioPower(t *testing.T) {
	cases := []struct {
		name    string
		answer  answer
		want    string
		wantErr string
	}{
		{name: "a powered radio is on", answer: answer{out: radioPowered}, want: "on"},
		{name: "an unpowered radio is off", answer: answer{out: radioUnpowered}, want: "off"},
		{name: "an answer naming no power state is an error carrying it", answer: answer{out: "en0 is not a Wi-Fi interface.\n"},
			wantErr: `/t/networksetup -getairportpower en0 named no power state: "en0 is not a Wi-Fi interface."`},
		{name: "a failed run is an error naming the tool", answer: answer{out: "denied", code: 4},
			wantErr: "/t/networksetup exited 4: denied"},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			r := newFakeRunner(t).on(argRadioPower, tc.answer)

			// Act.
			got, err := readRadioPower(context.Background(), r, tools, "en0")

			// Assert.
			gotErr := ""
			if err != nil {
				gotErr = err.Error()
			}
			if got != tc.want || gotErr != tc.wantErr {
				t.Fatalf("readRadioPower() = (%q, %q), want (%q, %q)", got, gotErr, tc.want, tc.wantErr)
			}
		})
	}
}

func TestReadAddress(t *testing.T) {
	cases := []struct {
		name    string
		answer  answer
		want    string
		wantErr string
	}{
		{name: "an address is answered", answer: answer{out: "192.168.4.40\n"}, want: "192.168.4.40"},
		{name: "a link-local address is answered as printed", answer: answer{out: "169.254.65.28\n"}, want: "169.254.65.28"},
		{name: "exit 1 with nothing printed is no address", answer: answer{code: 1}},
		{name: "exit 1 with something printed is an error naming it", answer: answer{out: "bad device", code: 1},
			wantErr: "/t/ipconfig getifaddr en0 exited 1: bad device"},
		{name: "another exit code is an error naming it", answer: answer{code: 2},
			wantErr: "/t/ipconfig getifaddr en0 exited 2: "},
		{name: "an answer that is no IPv4 address is an error carrying it", answer: answer{out: "fe80::1\n"},
			wantErr: `/t/ipconfig getifaddr en0 printed no IPv4 address: "fe80::1"`},
		{name: "a tool that cannot run is an error naming it", answer: answer{err: errors.New("no such file")},
			wantErr: "/t/ipconfig could not be run: no such file"},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			r := newFakeRunner(t).on(argAddress, tc.answer)

			// Act.
			got, err := readAddress(context.Background(), r, tools, "en0")

			// Assert.
			gotErr := ""
			if err != nil {
				gotErr = err.Error()
			}
			if got != tc.want || gotErr != tc.wantErr {
				t.Fatalf("readAddress() = (%q, %q), want (%q, %q)", got, gotErr, tc.want, tc.wantErr)
			}
		})
	}
}

func TestRoutable(t *testing.T) {
	cases := []struct {
		name string
		addr string
		want bool
	}{
		{name: "a DHCP address is routable", addr: "192.168.4.40", want: true},
		{name: "a self-assigned link-local address is not", addr: "169.254.65.28", want: false},
		{name: "no address is not", addr: "", want: false},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Act.
			got := routable(tc.addr)

			// Assert.
			if got != tc.want {
				t.Fatalf("routable(%q) = %v, want %v", tc.addr, got, tc.want)
			}
		})
	}
}

func TestProbeCountsALinkJoinedOnlyWithARoutableAddress(t *testing.T) {
	cases := []struct {
		name        string
		link        string
		address     *answer
		wantWifi    string
		wantAddress string
		wantErr     string
	}{
		{name: "an active link with an address is joined", link: summary(true, "Home"),
			address: &answer{out: "192.168.4.40\n"}, wantWifi: "joined", wantAddress: "192.168.4.40"},
		{name: "an active link with no address is not joined", link: summary(true, "Home"),
			address: &answer{code: 1}, wantWifi: "not_joined"},
		{name: "an active link with only a link-local address is not joined", link: summary(true, "Home"),
			address: &answer{out: "169.254.65.28\n"}, wantWifi: "not_joined", wantAddress: "169.254.65.28"},
		{name: "an inactive link reads no address", link: summary(false, ""), wantWifi: "not_joined"},
		{name: "an address that cannot be read leaves Wi-Fi unread", link: summary(true, "Home"),
			address: &answer{code: 2}, wantWifi: "unknown", wantErr: "/t/ipconfig getifaddr en0 exited 2: "},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange: an unscripted address read fails the test, so an inactive
			// link's case proves none is made.
			r := newFakeRunner(t).on(argPmsetRead, answer{out: pmsetOn}).on(argPorts, answer{out: ports}).
				on(argSummary, answer{out: tc.link})
			if tc.address != nil {
				r.on(argAddress, *tc.address)
			}

			// Act.
			rd := probe(context.Background(), r, tools)

			// Assert.
			gotErr := ""
			if rd.wifiErr != nil {
				gotErr = rd.wifiErr.Error()
			}
			if wifiArm(rd.state) != tc.wantWifi || rd.address != tc.wantAddress || gotErr != tc.wantErr {
				t.Fatalf("probe() = (%s, %q, %q), want (%s, %q, %q)", wifiArm(rd.state), rd.address, gotErr,
					tc.wantWifi, tc.wantAddress, tc.wantErr)
			}
		})
	}
}

func TestParseDHCP(t *testing.T) {
	cases := []struct {
		name    string
		summary string
		want    dhcpStanding
	}{
		{name: "a client that heard no server", summary: dhcpSummary("INIT", "no server"), want: dhcpStanding{state: "INIT", lastFailure: "no server"}},
		{name: "a bound client", summary: dhcpSummary("BOUND", ""), want: dhcpStanding{state: "BOUND"}},
		{name: "a summary with no IPv4 says nothing", summary: summary(true, "Home"), want: dhcpStanding{}},
		{name: "a lost link's summary names its failure", summary: "<dictionary> {\n  Active : FALSE\n  IPv4 : <array> {\n    0 : <dictionary> {\n" +
			"      ConfigMethod : DHCP\n      DHCP : <dictionary> {\n        State : INACTIVE\n      }\n      LastFailureStatus : media inactive\n    }\n  }\n}\n",
			want: dhcpStanding{state: "INACTIVE", lastFailure: "media inactive"}},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Act.
			got := parseDHCP(tc.summary)

			// Assert.
			if got != tc.want {
				t.Fatalf("parseDHCP() = %+v, want %+v", got, tc.want)
			}
		})
	}
}
