#!/usr/bin/env bash
# Renders the chart under several release names and checks that in-cluster
# URLs and Secret references point at the Services and Secrets the chart
# actually creates. Their names come from the release name, and Flux names
# releases "<namespace>-<name>", so a name hardcoded for a release called
# "the0" breaks real installs.
set -euo pipefail

CHART_DIR="$(cd "$(dirname "$0")/.." && pwd)"
failures=0

# The chart requires a JWT secret, so this always supplies one. --set also wins
# over the value in an example file.
render_chart() {
  local release=$1
  shift
  helm template "$release" "$CHART_DIR" --set the0Api.env.JWT_SECRET=render-test-secret "$@"
}

bot_controller_service() {
  render_chart "$1" --show-only templates/bot-controller.yaml \
    | awk '/^kind: Service$/ { svc = 1 } svc && /^  name: / { print $2; exit }'
}

api_env() {
  local release=$1 name=$2
  shift 2
  render_chart "$release" --show-only templates/the0-api.yaml "$@" \
    | awk -v n="$name" '$0 ~ "- name: " n "$" { getline; sub(/^ *value: /, ""); gsub(/"/, ""); print }'
}

controller_arg() {
  local release=$1 flag=$2
  shift 2
  render_chart "$release" --show-only templates/bot-controller.yaml "$@" \
    | awk -v f="--$flag=" 'index($0, f) { sub(/.*--[^=]*=/, ""); sub(/"$/, ""); print; exit }'
}

secret_name() {
  render_chart "$1" --show-only templates/secrets.yaml \
    | awk '/^kind: Secret$/ { s = 1 } s && /^  name: / { print $2; exit }'
}

check() {
  if [[ "$2" == "$3" ]]; then
    echo "ok   $1"
  else
    echo "FAIL $1: expected '$2', got '$3'"
    failures=$((failures + 1))
  fi
}

for release in the0 the0-the0 trading; do
  service=$(bot_controller_service "$release")
  check "api RUNTIME_QUERY_URL reaches the bot-controller Service (release $release)" \
    "http://$service:9477" "$(api_env "$release" RUNTIME_QUERY_URL)"
done

for release in the0 the0-the0 trading; do
  check "bot pods read storage credentials from the chart's Secret (release $release)" \
    "$(secret_name "$release")" "$(controller_arg "$release" storage-credentials-secret)"
done
check "bot pods read storage credentials from global.existingSecret" \
  "the0-secrets" "$(controller_arg the0-the0 storage-credentials-secret --set global.existingSecret=the0-secrets)"
check "bot pods read the access key from the Secret's minio-access-key" \
  "minio-access-key" "$(controller_arg the0 storage-credentials-access-key-field)"
check "bot pods read the secret key from the Secret's minio-secret-key" \
  "minio-secret-key" "$(controller_arg the0 storage-credentials-secret-key-field)"

override="http://query.example:9477"
check "api RUNTIME_QUERY_URL honours an explicit override" \
  "$override" "$(api_env the0 RUNTIME_QUERY_URL --set the0Api.env.RUNTIME_QUERY_URL="$override")"
check "api RUNTIME_QUERY_URL is set once when overridden" \
  "$override" "$(api_env the0 RUNTIME_QUERY_URL --set the0Api.env.RUNTIME_QUERY_URL="$override" | paste -sd ' ')"

# Each case below sets the values a self-hoster would, and every container
# must still agree with the api.
in_template='/^# Source: / { in_t = ($3 == t) }'

rendered_env() {
  awk -v t="the0/templates/$2" -v n="$3" "$in_template"'
    in_t && $0 ~ "^ *- name: " n "$" { getline; sub(/^ *value: /, ""); gsub(/"/, ""); print }
  ' "$1"
}

rendered_arg() {
  awk -v t="the0/templates/$2" -v f="--$3=" "$in_template"'
    in_t && index($0, f) { sub(/.*--[^=]*=/, ""); sub(/"$/, ""); print; exit }
  ' "$1"
}

# An empty reference value means the setting vanished from both sides, which
# check alone would accept.
check_agrees() {
  if [[ -z "$2" ]]; then
    echo "FAIL $1: the reference value is empty"
    failures=$((failures + 1))
  else
    check "$@"
  fi
}

rendering=$(mktemp)
trap 'rm -f "$rendering"' EXIT

shared_value_cases=(
  "defaults|"
  "in-cluster ports|--set nats.port=4333 --set minio.port=9100"
  "external NATS URL and S3|--set global.existingSecret=s --set nats.enabled=false --set nats.external.url=nats://nats.example:4222 --set minio.enabled=false --set minio.external.endpoint=s3.example.com --set minio.external.port=8443 --set minio.external.useSSL=false"
  "external NATS host and port|--set global.existingSecret=s --set nats.enabled=false --set nats.external.host=nats.example --set nats.external.port=4333"
  "custom logs bucket|--set the0Api.env.LOG_BUCKET=team-logs"
  "api code bucket|--set the0Api.env.CUSTOM_BOTS_BUCKET=team-code"
  "controller code bucket|--set botController.minio.bucket=team-code"
  "aws example|-f $CHART_DIR/examples/aws-production.yaml"
  "gcp example|-f $CHART_DIR/examples/gcp-production.yaml"
)

for release in the0 the0-the0 trading; do
  for shared_case in "${shared_value_cases[@]}"; do
    label="${shared_case%%|*} (release $release)"
    read -ra overrides <<< "${shared_case#*|}"
    # bash before 4.4 treats an empty "${overrides[@]}" as unbound under set -u.
    render_chart "$release" ${overrides[@]+"${overrides[@]}"} > "$rendering"

    api_nats=$(rendered_env "$rendering" the0-api.yaml NATS_URLS)
    check_agrees "controller NATS_URL matches api NATS_URLS: $label" \
      "$api_nats" "$(rendered_env "$rendering" bot-controller.yaml NATS_URL)"

    api_minio_host=$(rendered_env "$rendering" the0-api.yaml MINIO_ENDPOINT)
    api_minio_port=$(rendered_env "$rendering" the0-api.yaml MINIO_PORT)
    api_minio=""
    if [[ -n "$api_minio_host" && -n "$api_minio_port" ]]; then
      api_minio="$api_minio_host:$api_minio_port"
    fi
    check_agrees "controller MINIO_ENDPOINT matches api MINIO_ENDPOINT:MINIO_PORT: $label" \
      "$api_minio" "$(rendered_env "$rendering" bot-controller.yaml MINIO_ENDPOINT)"
    check_agrees "controller --minio-endpoint matches api MINIO_ENDPOINT:MINIO_PORT: $label" \
      "$api_minio" "$(rendered_arg "$rendering" bot-controller.yaml minio-endpoint)"
    check_agrees "gc MINIO_ENDPOINT matches api MINIO_ENDPOINT:MINIO_PORT: $label" \
      "$api_minio" "$(rendered_env "$rendering" gc-cronjob.yaml MINIO_ENDPOINT)"

    api_ssl=$(rendered_env "$rendering" the0-api.yaml MINIO_USE_SSL)
    check_agrees "controller MINIO_USE_SSL matches the api: $label" \
      "$api_ssl" "$(rendered_env "$rendering" bot-controller.yaml MINIO_USE_SSL)"
    check_agrees "gc MINIO_USE_SSL matches the api: $label" \
      "$api_ssl" "$(rendered_env "$rendering" gc-cronjob.yaml MINIO_USE_SSL)"

    api_logs=$(rendered_env "$rendering" the0-api.yaml LOG_BUCKET | paste -sd ' ')
    check_agrees "gc MINIO_LOGS_BUCKET matches api LOG_BUCKET: $label" \
      "$api_logs" "$(rendered_env "$rendering" gc-cronjob.yaml MINIO_LOGS_BUCKET)"
    check_agrees "controller MINIO_LOGS_BUCKET matches api LOG_BUCKET: $label" \
      "$api_logs" "$(rendered_env "$rendering" bot-controller.yaml MINIO_LOGS_BUCKET | paste -sd ' ')"

    api_code=$(rendered_env "$rendering" the0-api.yaml CUSTOM_BOTS_BUCKET | paste -sd ' ')
    check_agrees "controller MINIO_BUCKET matches api CUSTOM_BOTS_BUCKET: $label" \
      "$api_code" "$(rendered_env "$rendering" bot-controller.yaml MINIO_BUCKET | paste -sd ' ')"
    check_agrees "controller --minio-bucket matches api CUSTOM_BOTS_BUCKET: $label" \
      "$api_code" "$(rendered_arg "$rendering" bot-controller.yaml minio-bucket)"
  done
done

# The api and the controller both honour either code bucket value; the api's
# wins when both are set.
code_bucket_cases=(
  "defaults|custom-bots|"
  "api value|team-code|--set the0Api.env.CUSTOM_BOTS_BUCKET=team-code"
  "controller value|team-code|--set botController.minio.bucket=team-code"
  "both values|api-code|--set the0Api.env.CUSTOM_BOTS_BUCKET=api-code --set botController.minio.bucket=controller-code"
  "aws example|the0-custom-bots|-f $CHART_DIR/examples/aws-production.yaml"
  "gcp example|the0-custom-bots|-f $CHART_DIR/examples/gcp-production.yaml"
)
for code_case in "${code_bucket_cases[@]}"; do
  IFS='|' read -r label expected overrides_text <<< "$code_case"
  read -ra overrides <<< "$overrides_text"
  render_chart the0-the0 ${overrides[@]+"${overrides[@]}"} > "$rendering"
  check "api CUSTOM_BOTS_BUCKET is the code bucket: $label" \
    "$expected" "$(rendered_env "$rendering" the0-api.yaml CUSTOM_BOTS_BUCKET | paste -sd ' ')"
  check "controller --minio-bucket is the code bucket: $label" \
    "$expected" "$(rendered_arg "$rendering" bot-controller.yaml minio-bucket)"
done

for release in the0 the0-the0 trading; do
  render_chart "$release" --show-only templates/bot-controller.yaml > "$rendering"
  container_port=$(awk '/- name: query$/ { getline; if ($1 == "containerPort:") { print $2; exit } }' "$rendering")
  service_port=$(awk '/^kind: Service$/ { svc = 1 } svc && /- port: / { port = $3 } svc && /targetPort: query$/ { print port; exit }' "$rendering")
  query_url=$(api_env "$release" RUNTIME_QUERY_URL)
  check_agrees "bot-controller Service port matches the query containerPort (release $release)" \
    "$container_port" "$service_port"
  check_agrees "api RUNTIME_QUERY_URL dials the query containerPort (release $release)" \
    "$container_port" "${query_url##*:}"
done

# These call helm directly, because render_chart always supplies a secret.
jwt_error="the0Api.env.JWT_SECRET is missing"

check_refused() {
  local name=$1 output result
  shift
  if output=$(helm template the0 "$CHART_DIR" "$@" 2>&1); then
    result="rendered"
  elif [[ "$output" == *"$jwt_error"* ]]; then
    result="refused"
  else
    result="failed with another error: $output"
  fi
  check "$name" "refused" "$result"
}

check_refused "the chart refuses to render without a JWT secret"
check_refused "the chart refuses to render with an empty JWT secret" \
  --set the0Api.env.JWT_SECRET=
check_refused "the chart refuses to render with a blank JWT secret" \
  --set-string "the0Api.env.JWT_SECRET=  "
for published in your-jwt-secret-key CHANGEME; do
  check_refused "the chart refuses a JWT secret that the chart published: $published" \
    --set "the0Api.env.JWT_SECRET=$published"
done
for example in "$CHART_DIR"/examples/*.yaml; do
  check_refused "the chart refuses an example with no JWT secret of its own: $(basename "$example")" \
    -f "$example"
done

# The Secret must hold the supplied value, so a render alone is not enough.
for example in "$CHART_DIR/values.yaml" "$CHART_DIR"/examples/*.yaml; do
  check "the chart's Secret holds the supplied JWT secret: $(basename "$example")" \
    'jwt-secret: "render-test-secret"' \
    "$(render_chart the0 -f "$example" --show-only templates/secrets.yaml | awk '/jwt-secret:/ { print $1, $2 }')"
done

helm template the0 "$CHART_DIR" --set global.existingSecret=team-secrets > "$rendering"
check "global.existingSecret renders without a JWT secret value and creates no Secret" \
  "0" "$(grep -c '^kind: Secret$' "$rendering" || true)"
check "the api reads the JWT secret from global.existingSecret" \
  "team-secrets jwt-secret" \
  "$(awk '/- name: JWT_SECRET$/ { env = 1 } env && $1 == "name:" { name = $2 } env && $1 == "key:" { print name, $2; exit }' "$rendering")"

# Each object as kind/name. Only the first name after a kind is the object's
# own, because a roleRef also has one at the same indent.
objects() {
  awk '/^kind: / { kind = $2 } /^  name: / && kind != "" { print kind "/" $2; kind = "" }' "$1" \
    | LC_ALL=C sort
}

component_cases=(
  "frontend|the0Frontend.enabled|"
  "docs|the0Docs.enabled|"
  "api|the0Api.enabled|"
  "minio|minio.enabled|PersistentVolumeClaim"
)

for release in the0 the0-the0 trading; do
  controller=$(bot_controller_service "$release")
  fullname="${controller%-bot-controller}"
  render_chart "$release" > "$rendering"
  default_objects=$(objects "$rendering")

  for component_case in "${component_cases[@]}"; do
    IFS='|' read -r component value extra_kind <<< "$component_case"
    own_objects=$(
      {
        echo "Deployment/$fullname-$component"
        echo "Service/$fullname-$component"
        echo "Service/$fullname-$component-external"
        if [[ -n "$extra_kind" ]]; then echo "$extra_kind/$fullname-$component-pvc"; fi
      } | LC_ALL=C sort
    )
    # Without this, an incorrect name above would remove nothing from the
    # expected list.
    check "$component has all its objects by default (release $release)" \
      "$own_objects" "$(grep -xF "$own_objects" <<< "$default_objects")"

    # The chart does not render without MinIO unless it has an external endpoint.
    render_chart "$release" --set minio.external.endpoint=s3.example.com \
      --set "$value=false" > "$rendering"
    check "$value=false removes only the $component objects (release $release)" \
      "" "$(diff <(grep -vxF "$own_objects" <<< "$default_objects") <(objects "$rendering"))"
  done
done

# Prints each Ingress host, then its routes as path=service:port, so a host that
# has no routes also shows.
ingress_routes() {
  awk '
    /^kind: / { ingress = ($2 == "Ingress") }
    ingress && /^ *- host: / { gsub(/"/, "", $3); print $3 }
    ingress && /^ *- path: / { path = $3 }
    ingress && $1 == "name:" && path != "" { service = $2 }
    ingress && $1 == "number:" { print path "=" service ":" $2; path = "" }
  ' "$1" | paste -sd ' ' -
}

shared_host='ingress.hosts=[{"host":"one.example.com","paths":[
  {"path":"/","pathType":"Prefix","service":"frontend"},
  {"path":"/api","pathType":"Prefix","service":"api"},
  {"path":"/docs","pathType":"Prefix","service":"docs"},
  {"path":"/files","pathType":"Prefix","service":"minio"},
  {"path":"/custom","pathType":"Prefix","service":"custom"}]}]'

check_routes() {
  local name=$1 expected=$2
  shift 2
  render_chart trading --set ingress.enabled=true \
    --set minio.external.endpoint=s3.example.com "$@" > "$rendering"
  check "$name" "$expected" "$(ingress_routes "$rendering")"
}

check_routes "the Ingress routes to each component by default" \
  "the0.example.com /=trading-the0-frontend:3000 api.the0.example.com /=trading-the0-api:3000 docs.the0.example.com /=trading-the0-docs:8080"
check_routes "the Ingress omits the host of a disabled frontend" \
  "api.the0.example.com /=trading-the0-api:3000 docs.the0.example.com /=trading-the0-docs:8080" \
  --set the0Frontend.enabled=false
check_routes "the Ingress omits the host of disabled docs" \
  "the0.example.com /=trading-the0-frontend:3000 api.the0.example.com /=trading-the0-api:3000" \
  --set the0Docs.enabled=false
check_routes "a shared Ingress host routes to all its services" \
  "one.example.com /=trading-the0-frontend:3000 /api=trading-the0-api:3000 /docs=trading-the0-docs:8080 /files=trading-the0-minio:9000 /custom=trading-the0-custom:80" \
  --set-json "$shared_host"
check_routes "a shared Ingress host keeps the routes of enabled components" \
  "one.example.com /api=trading-the0-api:3000 /files=trading-the0-minio:9000 /custom=trading-the0-custom:80" \
  --set-json "$shared_host" --set the0Frontend.enabled=false --set the0Docs.enabled=false
check_routes "a shared Ingress host loses only the route of a disabled api" \
  "one.example.com /=trading-the0-frontend:3000 /docs=trading-the0-docs:8080 /files=trading-the0-minio:9000 /custom=trading-the0-custom:80" \
  --set-json "$shared_host" --set the0Api.enabled=false
check_routes "a shared Ingress host loses only the route of a disabled minio" \
  "one.example.com /=trading-the0-frontend:3000 /api=trading-the0-api:3000 /docs=trading-the0-docs:8080 /custom=trading-the0-custom:80" \
  --set-json "$shared_host" --set minio.enabled=false
check_routes "a shared Ingress host keeps a route to a service the chart does not control" \
  "one.example.com /custom=trading-the0-custom:80" \
  --set-json "$shared_host" --set the0Frontend.enabled=false --set the0Docs.enabled=false \
  --set the0Api.enabled=false --set minio.enabled=false

render_chart trading --set ingress.enabled=true --set the0Frontend.enabled=false \
  --set the0Docs.enabled=false --set the0Api.enabled=false > "$rendering"
check "the chart creates no Ingress when all its routes are to disabled components" \
  "0" "$(grep -c '^kind: Ingress$' "$rendering" || true)"

check "Artifact Hub annotations are valid and quoted" \
  "ok" "$(python3 "$CHART_DIR/tests/check-annotations.py" "$CHART_DIR/Chart.yaml")"

if ((failures > 0)); then
  echo "$failures check(s) failed"
  exit 1
fi
