package persistentwifi

import (
	"reflect"
	"runtime"
	"testing"

	"zettel/daemon/internal/appfreeze"
	"zettel/logging/zettelhome"
)

func TestConfigFromEnv(t *testing.T) {
	cases := []struct {
		name    string
		env     map[string]string
		want    Config
		wantErr bool
	}{
		{
			name:    "a HOME that is not absolute is refused: the Wi-Fi helper could not be found",
			env:     map[string]string{"HOME": "home/owner"},
			wantErr: true,
		},
		{
			name:    "no HOME is refused",
			env:     map[string]string{},
			wantErr: true,
		},
		{
			name: "unset is the production layout and no hotspot",
			env:  map[string]string{"HOME": "/home/owner"},
			want: Config{Platform: "darwin", Tools: homeTools(), WarpCli: "/usr/local/bin/warp-cli", FreezeApps: appfreeze.DefaultApps},
		},
		{
			name: "the freeze list names the applications",
			env:  map[string]string{"HOME": "/home/owner", appfreeze.EnvApps: "Slack, Discord"},
			want: Config{Platform: "darwin", Tools: homeTools(), WarpCli: "/usr/local/bin/warp-cli", FreezeApps: []string{"Slack", "Discord"}},
		},
		{
			name:    "a freeze list naming a terminal is refused",
			env:     map[string]string{"HOME": "/home/owner", appfreeze.EnvApps: "Slack,Terminal"},
			wantErr: true,
		},
		{
			name: "a fake host freezes nothing unless told to",
			env:  map[string]string{EnvToolsDir: "/fake/bin", EnvLid: "open", EnvPowerSource: "ac"},
			want: Config{Platform: "darwin", Tools: ToolsIn("/fake/bin"), WarpCli: "/fake/bin/warp-cli", FakeLid: "open", FakePowerSource: "ac"},
		},
		{
			name: "a fake host freezes what it is told to",
			env:  map[string]string{EnvToolsDir: "/fake/bin", EnvLid: "open", EnvPowerSource: "ac", appfreeze.EnvApps: "Slack"},
			want: Config{Platform: "darwin", Tools: ToolsIn("/fake/bin"), WarpCli: "/fake/bin/warp-cli", FakeLid: "open", FakePowerSource: "ac", FreezeApps: []string{"Slack"}},
		},
		{
			name: "a tools dir resolves every tool there by its base name, with its fake lid",
			env:  map[string]string{EnvToolsDir: "/fake/bin", EnvLid: "/fake/lid", EnvPowerSource: "ac"},
			want: Config{Platform: "darwin", Tools: Tools{
				Sudo: "/fake/bin/sudo", Pmset: "/fake/bin/pmset", Ipconfig: "/fake/bin/ipconfig",
				Networksetup: "/fake/bin/networksetup",
				Caffeinate:   "/fake/bin/caffeinate", Brightness: "/fake/bin/mac-brightness", Ps: "/fake/bin/ps",
				Pkill: "/fake/bin/pkill", Open: "/fake/bin/open", SystemProfiler: "/fake/bin/system_profiler", Log: "/fake/bin/log",
				WifiApp: "/fake/bin/ZettelWifi.app",
			}, WarpCli: "/fake/bin/warp-cli", FakeLid: "/fake/lid", FakePowerSource: "ac"},
		},
		{
			name:    "a tools dir without a fake lid is refused",
			env:     map[string]string{EnvToolsDir: "/fake/bin", EnvPowerSource: "ac"},
			wantErr: true,
		},
		{
			name:    "a fake lid without a tools dir is refused",
			env:     map[string]string{EnvLid: "/fake/lid"},
			wantErr: true,
		},
		{
			name:    "a tools dir and a fake lid without a fake power source are refused",
			env:     map[string]string{EnvToolsDir: "/fake/bin", EnvLid: "open"},
			wantErr: true,
		},
		{
			name:    "a fake power source without a tools dir is refused",
			env:     map[string]string{"HOME": "/home/owner", EnvPowerSource: "battery"},
			wantErr: true,
		},
		{
			name: "a power source state is a fixed power source",
			env:  map[string]string{EnvToolsDir: "/fake/bin", EnvLid: "open", EnvPowerSource: "battery"},
			want: Config{Platform: "darwin", Tools: ToolsIn("/fake/bin"), WarpCli: "/fake/bin/warp-cli", FakeLid: "open", FakePowerSource: "battery"},
		},
		{
			name: "an absolute power source socket is a socket power source",
			env:  map[string]string{EnvToolsDir: "/fake/bin", EnvLid: "open", EnvPowerSource: "/fake/power"},
			want: Config{Platform: "darwin", Tools: ToolsIn("/fake/bin"), WarpCli: "/fake/bin/warp-cli", FakeLid: "open", FakePowerSource: "/fake/power"},
		},
		{
			name:    "a relative power source socket is refused",
			env:     map[string]string{EnvToolsDir: "/fake/bin", EnvLid: "open", EnvPowerSource: "fake/power"},
			wantErr: true,
		},
		{
			name: "a lid state is a fixed lid",
			env:  map[string]string{EnvToolsDir: "/fake/bin", EnvLid: "open", EnvPowerSource: "ac"},
			want: Config{Platform: "darwin", Tools: ToolsIn("/fake/bin"), WarpCli: "/fake/bin/warp-cli", FakeLid: "open", FakePowerSource: "ac"},
		},
		{
			name:    "a relative lid socket is refused",
			env:     map[string]string{EnvToolsDir: "/fake/bin", EnvLid: "fake/lid", EnvPowerSource: "ac"},
			wantErr: true,
		},
		{
			name: "a hotspot override names the hotspot",
			env:  map[string]string{"HOME": "/home/owner", EnvHotspot: "Other Phone"},
			want: Config{Platform: "darwin", Tools: homeTools(), WarpCli: "/usr/local/bin/warp-cli", Hotspot: "Other Phone", FreezeApps: appfreeze.DefaultApps},
		},
		{
			name:    "a relative tools dir is refused",
			env:     map[string]string{EnvToolsDir: "fake/bin", EnvLid: "/fake/lid", EnvPowerSource: "ac"},
			wantErr: true,
		},
		{
			name:    "a blank hotspot is refused",
			env:     map[string]string{"HOME": "/home/owner", EnvHotspot: "   "},
			wantErr: true,
		},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			getenv := func(k string) string { return tc.env[k] }

			// Act.
			got, err := configFromEnv("darwin", getenv)

			// Assert.
			if tc.wantErr {
				if err == nil {
					t.Fatalf("configFromEnv() = %+v, want a refusal", got)
				}
				return
			}
			if err != nil {
				t.Fatalf("configFromEnv() error = %v", err)
			}
			if !reflect.DeepEqual(got, tc.want) {
				t.Fatalf("configFromEnv() = %+v, want %+v", got, tc.want)
			}
		})
	}
}

func TestSameNetworkFoldsTheApostropheSpellings(t *testing.T) {
	cases := []struct {
		a, b string
		want bool
	}{
		{"Someone's iPhone", "Someone’s iPhone", true},
		{"Someone‘s iPhone", "Someone’s iPhone", true},
		{"Someone's iPhone", "Someones iPhone", false},
		{"", "", false},
	}
	for _, tc := range cases {
		t.Run(tc.a+"|"+tc.b, func(t *testing.T) {
			// Act, Assert.
			if got := sameNetwork(tc.a, tc.b); got != tc.want {
				t.Fatalf("sameNetwork(%q, %q) = %v, want %v", tc.a, tc.b, got, tc.want)
			}
		})
	}
}

// homeTools is the production layout for HOME /home/owner.
func homeTools() Tools {
	t := DefaultTools()
	home, err := zettelhome.From(func(string) string { return "" }, "darwin", "/home/owner")
	if err != nil {
		panic(err)
	}
	t.WifiApp = WifiAppIn(home)
	return t
}

func TestConfigFromEnvNamesThisPlatform(t *testing.T) {
	// Act
	got, err := ConfigFromEnv(func(k string) string {
		if k == "HOME" {
			return "/home/u"
		}
		return ""
	})

	// Assert
	if err != nil || got.Platform != runtime.GOOS {
		t.Fatalf("ConfigFromEnv() = (%+v, %v), want the platform %s", got, err, runtime.GOOS)
	}
}

func TestConfigFromEnvOnLinux(t *testing.T) {
	tests := []struct {
		name string
		env  map[string]string
		want Config
	}{
		{name: "the freedesktop tools", env: map[string]string{appfreeze.EnvApps: "none"},
			want: Config{Platform: "linux", Linux: DefaultLinuxTools(), WarpCli: "/usr/bin/warp-cli"}},
		{name: "fake tools from one directory", env: map[string]string{EnvToolsDir: "/fake/bin", EnvLid: "open", EnvPowerSource: "ac"},
			want: Config{Platform: "linux", Linux: LinuxToolsIn("/fake/bin"), WarpCli: "/fake/bin/warp-cli", FakeLid: "open", FakePowerSource: "ac"}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got, err := configFromEnv("linux", func(k string) string { return tt.env[k] })

			// Assert
			if err != nil || !reflect.DeepEqual(got, tt.want) {
				t.Fatalf("configFromEnv(linux) = (%+v, %v), want %+v", got, err, tt.want)
			}
		})
	}
}

func TestToolsFromEnvOnMacOS(t *testing.T) {
	tests := []struct {
		name    string
		env     map[string]string
		want    Tools
		wantErr bool
	}{
		{"unset is the production layout under HOME", map[string]string{"HOME": "/home/owner"}, homeTools(), false},
		{"a tools dir resolves every tool from it", map[string]string{EnvToolsDir: "/fakes"}, ToolsIn("/fakes"), false},
		{"a relative tools dir is refused", map[string]string{EnvToolsDir: "fakes"}, Tools{}, true},
		{"a HOME that is not absolute is refused", map[string]string{"HOME": "home/owner"}, Tools{}, true},
		{"the lid, the hotspot and the freeze list are not this resolver's", map[string]string{"HOME": "/home/owner", EnvLid: "bogus", appfreeze.EnvApps: "Terminal"}, homeTools(), false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			getenv := func(k string) string { return tt.env[k] }

			// Act
			got, _, err := toolsFromEnv("darwin", getenv)

			// Assert
			if (err != nil) != tt.wantErr {
				t.Fatalf("toolsFromEnv() error = %v, wantErr %v", err, tt.wantErr)
			}
			if !tt.wantErr && !reflect.DeepEqual(got, tt.want) {
				t.Fatalf("toolsFromEnv() = %+v, want %+v", got, tt.want)
			}
		})
	}
}

func TestToolsFromEnvResolvesThisPlatformsTools(t *testing.T) {
	// Act
	_, err := ToolsFromEnv(func(k string) string {
		if k == "HOME" {
			return "/home/u"
		}
		return ""
	})

	// Assert
	if err != nil {
		t.Fatalf("ToolsFromEnv() error = %v", err)
	}
}
