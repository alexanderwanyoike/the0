package local

import (
	"os"
	"path/filepath"
	"regexp"
	"strings"
	"testing"

	"gopkg.in/yaml.v3"
)

type composeService struct {
	Environment map[string]string `yaml:"environment"`
	ExtraHosts  []string          `yaml:"extra_hosts"`
	Ports       []string          `yaml:"ports"`
	Healthcheck struct {
		Test []string `yaml:"test"`
	} `yaml:"healthcheck"`
}

var composeVariable = regexp.MustCompile(`\$\{([A-Za-z_][A-Za-z0-9_]*)(:-([^}]*))?\}`)

func loadCompose(t *testing.T, file []byte, vars map[string]string) map[string]composeService {
	t.Helper()
	text := strings.ReplaceAll(string(file), "{{REPO_PATH}}", "/repo")
	text = composeVariable.ReplaceAllStringFunc(text, func(ref string) string {
		m := composeVariable.FindStringSubmatch(ref)
		if v, ok := vars[m[1]]; ok && v != "" {
			return v
		}
		return m[3]
	})
	var doc struct {
		Services map[string]composeService `yaml:"services"`
	}
	if err := yaml.Unmarshal([]byte(text), &doc); err != nil {
		t.Fatalf("parse compose file: %v", err)
	}
	return doc.Services
}

var baseComposeFiles = map[string][]byte{
	"docker-compose.yml":          embeddedComposeFile,
	"docker-compose.prebuilt.yml": embeddedComposePrebuiltFile,
}

func TestComposeFiles_RuntimeServicesReadTheApisSettings(t *testing.T) {
	pairs := []struct {
		setting string
		api     func(env map[string]string) string
		runtime string
		readers []string
	}{
		{"NATS URL", func(env map[string]string) string { return env["NATS_URLS"] }, "NATS_URL",
			[]string{"bot-runner", "bot-scheduler"}},
		{"MinIO endpoint", func(env map[string]string) string {
			return env["MINIO_ENDPOINT"] + ":" + env["MINIO_PORT"]
		}, "MINIO_ENDPOINT", []string{"bot-runner", "bot-scheduler", "gc", "query-server"}},
		{"MinIO SSL", func(env map[string]string) string { return env["MINIO_USE_SSL"] }, "MINIO_USE_SSL",
			[]string{"bot-runner", "bot-scheduler", "gc", "query-server"}},
		{"logs bucket", func(env map[string]string) string { return env["LOG_BUCKET"] }, "MINIO_LOGS_BUCKET",
			[]string{"bot-runner", "bot-scheduler", "gc"}},
		{"code bucket", func(env map[string]string) string { return env["CUSTOM_BOTS_BUCKET"] }, "MINIO_CODE_BUCKET",
			[]string{"bot-runner", "bot-scheduler", "query-server"}},
	}

	for name, file := range baseComposeFiles {
		services := loadCompose(t, file, nil)
		api := services["the0-api"].Environment
		for _, pair := range pairs {
			want := pair.api(api)
			for _, svc := range pair.readers {
				got, ok := services[svc].Environment[pair.runtime]
				if !ok {
					t.Errorf("%s: %s does not set %s", name, svc, pair.runtime)
					continue
				}
				if got != want {
					t.Errorf("%s: %s %s = %q, the api's %s is %q", name, svc, pair.runtime, got, pair.setting, want)
				}
			}
		}
	}
}

// YAML aliases do not reach across files, so the dev overlay leaves the
// shared settings to the base file rather than repeating them. NATS_URL is
// the runtime's name, which the api never reads.
func TestComposeDevOverlay_LeavesSharedSettingsToTheBaseFile(t *testing.T) {
	api := loadCompose(t, embeddedComposeDevFile, nil)["the0-api"].Environment
	for _, name := range []string{"NATS_URLS", "NATS_URL", "MINIO_ENDPOINT", "LOG_BUCKET", "CUSTOM_BOTS_BUCKET", "RUNTIME_QUERY_URL"} {
		if value, ok := api[name]; ok {
			t.Errorf("docker-compose.dev.yml sets the api's %s to %q; leave it to docker-compose.yml", name, value)
		}
	}
}

func TestComposeFiles_QueryPortAgrees(t *testing.T) {
	for name, file := range baseComposeFiles {
		services := loadCompose(t, file, nil)
		assertQueryPort(t, name, services, "9477")
	}
}

func assertQueryPort(t *testing.T, name string, services map[string]composeService, port string) {
	t.Helper()
	query := services["query-server"]
	if got := query.Environment["QUERY_SERVER_PORT"]; got != port {
		t.Errorf("%s: query-server QUERY_SERVER_PORT = %q, want %q", name, got, port)
	}
	if published := "127.0.0.1:" + port + ":" + port; !containsString(query.Ports, published) {
		t.Errorf("%s: query-server ports %v do not include %s", name, query.Ports, published)
	}
	if health := strings.Join(query.Healthcheck.Test, " "); !strings.Contains(health, "localhost:"+port+"/") {
		t.Errorf("%s: query-server healthcheck %q does not probe port %s", name, health, port)
	}
	want := "http://query-server:" + port
	if got := services["the0-api"].Environment["RUNTIME_QUERY_URL"]; got != want {
		t.Errorf("%s: api RUNTIME_QUERY_URL = %q, want %q", name, got, want)
	}
}

func containsString(values []string, want string) bool {
	for _, v := range values {
		if v == want {
			return true
		}
	}
	return false
}

// On Linux, a container cannot reach a port that is published only on the
// host's 127.0.0.1.
func TestComposeDevOverlay_GivesTheApiNoExtraHosts(t *testing.T) {
	api := loadCompose(t, embeddedComposeDevFile, nil)["the0-api"]
	if len(api.ExtraHosts) > 0 {
		t.Errorf("docker-compose.dev.yml gives the api extra_hosts %v; use Compose service names", api.ExtraHosts)
	}
}

// The stack is for local use only. Docker publishes a port without a host
// address on every network interface. The test includes the overlay because
// Compose adds its ports to the base file's ports.
func TestComposeFiles_PublishPortsOnlyOnThisComputer(t *testing.T) {
	files := map[string][]byte{"docker-compose.dev.yml": embeddedComposeDevFile}
	for name, file := range baseComposeFiles {
		files[name] = file
	}

	for name, file := range files {
		for svc, service := range loadCompose(t, file, nil) {
			for _, port := range service.Ports {
				if !strings.HasPrefix(port, "127.0.0.1:") {
					t.Errorf("%s: %s publishes %q; start it with 127.0.0.1:", name, svc, port)
				}
			}
		}
	}
}

// Docker creates a missing bind-mount source as an empty root-owned
// directory, so a stale path litters the user's checkout instead of failing.
func TestComposeFiles_UseOnlyRepoPathsThatExist(t *testing.T) {
	repoRoot := filepath.Join("..", "..", "..")
	repoPath := regexp.MustCompile(`\{\{REPO_PATH\}\}/([^\s:]+)`)
	sourceFiles := map[string][]byte{
		"docker-compose.yml":     embeddedComposeFile,
		"docker-compose.dev.yml": embeddedComposeDevFile,
	}

	for name, file := range sourceFiles {
		for _, m := range repoPath.FindAllSubmatch(file, -1) {
			rel := string(m[1])
			if _, err := os.Stat(filepath.Join(repoRoot, rel)); err != nil {
				t.Errorf("%s uses {{REPO_PATH}}/%s, which is not in the repo", name, rel)
			}
		}
	}
}
