// Package usage embeds the shared usage SQL, its manifest, the pinned DuckDB
// version and the golden test cases, so that other programs can import them.
package usage

import (
	"embed"
	"encoding/json"
	"strings"
)

// Files holds sql/*.sql, manifest.json, DUCKDB_VERSION and testdata.
//
//go:embed sql/*.sql manifest.json DUCKDB_VERSION all:testdata
var Files embed.FS

// Column is one column of a dataset view.
type Column struct {
	Name    string  `json:"name"`
	Type    string  `json:"type"`
	Default *string `json:"default"`
}

// Dataset describes one input dataset and the view the SQL reads.
type Dataset struct {
	View    string   `json:"view"`
	Kind    string   `json:"kind"`
	Path    string   `json:"path"`
	Columns []Column `json:"columns"`
}

// Manifest lists the output tables and the input datasets.
type Manifest struct {
	Tables   []string  `json:"tables"`
	Datasets []Dataset `json:"datasets"`
}

// LoadManifest parses the embedded manifest.json.
func LoadManifest() (Manifest, error) {
	var m Manifest
	b, err := Files.ReadFile("manifest.json")
	if err != nil {
		return m, err
	}
	err = json.Unmarshal(b, &m)
	return m, err
}

// Query returns the contents of sql/<table>.sql.
func Query(table string) (string, error) {
	b, err := Files.ReadFile("sql/" + table + ".sql")
	if err != nil {
		return "", err
	}
	return string(b), nil
}

// DuckDBVersion returns the pinned DuckDB core version.
func DuckDBVersion() string {
	b, err := Files.ReadFile("DUCKDB_VERSION")
	if err != nil {
		return ""
	}
	return strings.TrimSpace(string(b))
}

// GoldenCases returns the names of the case directories under testdata.
func GoldenCases() ([]string, error) {
	entries, err := Files.ReadDir("testdata")
	if err != nil {
		return nil, err
	}
	var names []string
	for _, e := range entries {
		if e.IsDir() {
			names = append(names, e.Name())
		}
	}
	return names, nil
}
