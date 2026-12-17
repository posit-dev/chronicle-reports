package usage

import (
	"encoding/json"
	"regexp"
	"strings"
	"testing"
)

func TestLoadManifest(t *testing.T) {
	m, err := LoadManifest()
	if err != nil {
		t.Fatal(err)
	}
	want := []string{"active_users", "content_hits", "content_deployments", "sessions"}
	if len(m.Tables) != len(want) {
		t.Fatalf("tables = %v, want %v", m.Tables, want)
	}
	for i := range want {
		if m.Tables[i] != want[i] {
			t.Fatalf("tables = %v, want %v", m.Tables, want)
		}
	}
	if len(m.Datasets) != 4 {
		t.Fatalf("got %d datasets, want 4", len(m.Datasets))
	}
	for _, d := range m.Datasets {
		if d.Kind != "curated" && d.Kind != "daily" {
			t.Errorf("dataset %s has kind %q", d.View, d.Kind)
		}
	}
	for _, d := range m.Datasets {
		if d.View != "connect_hits" {
			continue
		}
		found := false
		for _, c := range d.Columns {
			if c.Name == "product_id" {
				found = true
				if c.Default == nil || *c.Default != "" {
					t.Errorf("product_id default = %v, want empty string", c.Default)
				}
			}
		}
		if !found {
			t.Error("connect_hits has no product_id column")
		}
	}
}

func TestQueryExistsForEveryTable(t *testing.T) {
	m, err := LoadManifest()
	if err != nil {
		t.Fatal(err)
	}
	for _, table := range m.Tables {
		q, err := Query(table)
		if err != nil {
			t.Fatal(err)
		}
		if !strings.Contains(q, "ORDER BY ALL") || !strings.Contains(q, "usage_window") {
			t.Errorf("sql/%s.sql lacks ORDER BY ALL or usage_window", table)
		}
	}
}

func TestDuckDBVersion(t *testing.T) {
	if !regexp.MustCompile(`^\d+\.\d+\.\d+$`).MatchString(DuckDBVersion()) {
		t.Errorf("bad version %q", DuckDBVersion())
	}
}

func TestGoldenCases(t *testing.T) {
	cases, err := GoldenCases()
	if err != nil {
		t.Fatal(err)
	}
	if len(cases) < 18 {
		t.Fatalf("got %d cases, want at least 18", len(cases))
	}
	m, err := LoadManifest()
	if err != nil {
		t.Fatal(err)
	}
	// servers is in every expected.json but not yet in the manifest
	tables := append([]string{"servers"}, m.Tables...)
	for _, c := range cases {
		for _, p := range []string{"case.json", "expected.json"} {
			if _, err := Files.ReadFile("testdata/" + c + "/" + p); err != nil {
				t.Errorf("%s: %v", c, err)
			}
		}
		if _, err := Files.ReadDir("testdata/" + c + "/data"); err != nil {
			t.Errorf("%s: %v", c, err)
		}
		b, err := Files.ReadFile("testdata/" + c + "/expected.json")
		if err != nil {
			continue
		}
		var expected struct {
			Tables map[string]json.RawMessage `json:"tables"`
		}
		if err := json.Unmarshal(b, &expected); err != nil {
			t.Errorf("%s: %v", c, err)
			continue
		}
		for _, table := range tables {
			if _, ok := expected.Tables[table]; !ok {
				t.Errorf("%s: expected.json has no %s table", c, table)
			}
		}
	}
}
