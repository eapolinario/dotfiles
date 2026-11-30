#!/usr/bin/env bash

set -euo pipefail

readonly DEFAULT_PUBLIC_HOST='1.1.1.1'
readonly DEFAULT_CONNECT_URL='https://1.1.1.1/'
readonly DEFAULT_DNS_HOST='www.cloudflare.com'
readonly DEFAULT_DOWNLOAD_URL='https://proof.ovh.net/files/100Mb.dat'

public_host="$DEFAULT_PUBLIC_HOST"
connect_url="$DEFAULT_CONNECT_URL"
dns_host="$DEFAULT_DNS_HOST"
download_url="$DEFAULT_DOWNLOAD_URL"
gateway=''
upstream=''
label="$(hostname 2>/dev/null || uname -n 2>/dev/null || printf 'network')"
output_root='./network-latency-results'
attempts=20
rounds=3
ping_count=30
timeout=8
download_timeout=90
download_range='0-10485759'

usage() {
  printf '%s\n' \
    'Usage: network-latency-test.sh [OPTIONS]' \
    '' \
    'Measure fresh TCP/TLS connection latency, latency under download load,' \
    'public/gateway/upstream ping, TCP retransmit counters, and interface counters.' \
    '' \
    '  -l, --label LABEL          Label saved in the report (default: hostname)' \
    '  -o, --output DIR           Output root (default: ./network-latency-results)' \
    '  -u, --public-host HOST     Public ping host (default: 1.1.1.1)' \
    '      --connect-url URL       URL for fresh connection samples (default: https://1.1.1.1/)' \
    '      --dns-host HOST         Host for five DNS/curl samples (default: www.cloudflare.com)' \
    '      --download-url URL      URL used to create download load' \
    '      --gateway HOST          Gateway IP override' \
    '      --upstream HOST         Optional second-hop/upstream IP override' \
    '  -a, --attempts COUNT       Fresh HTTPS attempts per round (default: 20)' \
    '  -r, --rounds COUNT         Loaded rounds (default: 3)' \
    '  -p, --ping-count COUNT     Ping packets per sample (default: 30)' \
    '  -t, --timeout SECONDS      Per-connection timeout (default: 8)' \
    '  -d, --download-timeout SEC Download timeout (default: 90)' \
    '      --download-range RANGE  Download range for each worker transfer (default: 0-10485759)' \
    '      --no-dns               Skip DNS measurements' \
    '  -h, --help                 Show this help' \
    '' \
    'The script does not change routes, disable Wi-Fi, enable services, or require sudo.' \
    'Raw TSV and ping logs are saved beside the human-readable report.'
}

fail() {
  printf 'ERROR: %s\n' "$*" >&2
  exit 1
}

require_cmd() {
  command -v "$1" >/dev/null 2>&1 || fail "Missing dependency: $1"
}

positive_integer() {
  [[ "$1" =~ ^[1-9][0-9]*$ ]] || fail "$2 must be a positive integer"
}

parse_args() {
  while (($#)); do
    case "$1" in
      -l | --label)
        (($# >= 2)) || fail "$1 requires a value"
        label="$2"
        shift 2
        ;;
      -o | --output)
        (($# >= 2)) || fail "$1 requires a value"
        output_root="$2"
        shift 2
        ;;
      -u | --public-host)
        (($# >= 2)) || fail "$1 requires a value"
        public_host="$2"
        shift 2
        ;;
      --connect-url)
        (($# >= 2)) || fail "$1 requires a value"
        connect_url="$2"
        shift 2
        ;;
      --dns-host)
        (($# >= 2)) || fail "$1 requires a value"
        dns_host="$2"
        shift 2
        ;;
      --download-url)
        (($# >= 2)) || fail "$1 requires a value"
        download_url="$2"
        shift 2
        ;;
      --gateway)
        (($# >= 2)) || fail "$1 requires a value"
        gateway="$2"
        shift 2
        ;;
      --upstream)
        (($# >= 2)) || fail "$1 requires a value"
        upstream="$2"
        shift 2
        ;;
      -a | --attempts)
        (($# >= 2)) || fail "$1 requires a value"
        attempts="$2"
        shift 2
        ;;
      -r | --rounds)
        (($# >= 2)) || fail "$1 requires a value"
        rounds="$2"
        shift 2
        ;;
      -p | --ping-count)
        (($# >= 2)) || fail "$1 requires a value"
        ping_count="$2"
        shift 2
        ;;
      -t | --timeout)
        (($# >= 2)) || fail "$1 requires a value"
        timeout="$2"
        shift 2
        ;;
      -d | --download-timeout)
        (($# >= 2)) || fail "$1 requires a value"
        download_timeout="$2"
        shift 2
        ;;
      --download-range)
        (($# >= 2)) || fail "$1 requires a value"
        download_range="$2"
        shift 2
        ;;
      --no-dns)
        dns_host=''
        shift
        ;;
      -h | --help)
        usage
        exit 0
        ;;
      *)
        fail "Unknown option: $1"
        ;;
    esac
  done

  positive_integer "$attempts" 'attempt count'
  positive_integer "$rounds" 'loaded round count'
  positive_integer "$ping_count" 'ping packet count'
  positive_integer "$timeout" 'connection timeout'
  positive_integer "$download_timeout" 'download timeout'
  [[ -n "$download_range" ]] || fail 'download range cannot be empty'
}

require_cmd curl
require_cmd ping
require_cmd awk
require_cmd sed
require_cmd grep
require_cmd sort

parse_args "$@"

sanitized_label=$(printf '%s' "$label" | sed 's/[^A-Za-z0-9_.-]/-/g')
[[ -n "$sanitized_label" ]] || sanitized_label='network'
runtime_timestamp=$(date -u +%Y%m%dT%H%M%SZ)
readonly result_dir="$output_root/$sanitized_label-$runtime_timestamp"
mkdir -p "$result_dir"
readonly report_file="$result_dir/report.txt"
: >"$report_file"

declare -a background_pids=()

cleanup() {
  local pid
  for pid in "${background_pids[@]}"; do
    kill "$pid" 2>/dev/null || true
  done
}
trap cleanup EXIT

log() {
  printf '%s\n' "$*" | tee -a "$report_file"
}

section() {
  printf '\n' | tee -a "$report_file"
  log "=== $* ==="
}

detect_route() {
  if command -v ip >/dev/null 2>&1; then
    route_line=$(ip route get "$public_host" 2>/dev/null || true)
    interface_name=$(printf '%s\n' "$route_line" | awk '{for (i=1;i<=NF;i++) if ($i=="dev") {print $(i+1); exit}}')
    detected_gateway=$(printf '%s\n' "$route_line" | awk '{for (i=1;i<=NF;i++) if ($i=="via") {print $(i+1); exit}}')
    if [[ -z "$detected_gateway" && -n "$interface_name" ]]; then
      detected_gateway=$(ip route show default dev "$interface_name" 2>/dev/null | awk '/^default/ {print $3; exit}')
    fi
  elif command -v route >/dev/null 2>&1; then
    route_line=$(route -n get "$public_host" 2>/dev/null || true)
    interface_name=$(printf '%s\n' "$route_line" | sed -n 's/^ *interface: *//p' | head -n 1)
    detected_gateway=$(printf '%s\n' "$route_line" | sed -n 's/^ *gateway: *//p' | head -n 1)
  else
    route_line='Route lookup unavailable'
    interface_name=''
    detected_gateway=''
  fi

  [[ -n "$gateway" ]] || gateway="$detected_gateway"
}

append_url_query() {
  local url="$1"
  local key="$2"
  local value="$3"
  if [[ "$url" == *\?* ]]; then
    printf '%s&%s=%s' "$url" "$key" "$value"
  else
    printf '%s?%s=%s' "$url" "$key" "$value"
  fi
}

run_attempts() {
  local output_file="$1"
  local phase="$2"
  local active_marker="${3:-}"
  local attempt
  local probe_url
  local probe_status
  local probe_load_active

  : >"$output_file"
  for ((attempt = 1; attempt <= attempts; attempt++)); do
    probe_url=$(append_url_query "$connect_url" 'network-latency-test' "${phase}-${attempt}")
    if curl --noproxy '*' --ipv4 --insecure --silent --show-error \
      --max-time "$timeout" \
      --header 'Connection: close' \
      --output /dev/null \
      --write-out "${attempt}\t%{time_namelookup}\t%{time_connect}\t%{time_appconnect}\t%{time_starttransfer}\t%{time_total}\t%{http_code}\t%{remote_ip}\t%{num_connects}" \
      "$probe_url" >>"$output_file" 2>>"$result_dir/curl-errors.txt"; then
      probe_status=0
    else
      probe_status=$?
    fi
    probe_load_active=0
    if [[ -n "$active_marker" && -e "$active_marker" ]]; then
      probe_load_active=1
    fi
    printf '\t%s\t%s\n' "$probe_status" "$probe_load_active" >>"$output_file"
  done
}

run_download_worker() {
  local marker="$1"
  local active_marker="$2"
  local output_file="$3"
  local curl_pid=''
  local curl_status

  stop_worker() {
    if [[ -n "$curl_pid" ]]; then
      kill "$curl_pid" 2>/dev/null || true
      wait "$curl_pid" 2>/dev/null || true
    fi
    rm -f "$active_marker"
  }
  trap 'stop_worker; exit 0' TERM INT HUP

  : >"$output_file"
  while [[ -e "$marker" ]]; do
    : >"$active_marker"
    curl --noproxy '*' --ipv4 --location --range "$download_range" --silent --show-error \
      --max-time "$download_timeout" \
      --output /dev/null \
      --write-out 'download_bytes=%{size_download} download_bps=%{speed_download} total_seconds=%{time_total} http=%{http_code}' \
      "$download_url" >>"$output_file" 2>>"$result_dir/curl-errors.txt" &
    curl_pid=$!
    if wait "$curl_pid"; then
      curl_status=0
    else
      curl_status=$?
    fi
    curl_pid=''
    rm -f "$active_marker"
    printf ' worker_status=%d\n' "$curl_status" >>"$output_file"
    sleep 0.1
  done
}

download_worker_summary() {
  local output_file="$1"
  awk '
    {
      bytes=0
      http_status=0
      worker_status=-1
      for (i=1; i<=NF; i++) {
        if ($i ~ /^download_bytes=/) {
          split($i, part, "=")
          bytes=part[2]+0
        } else if ($i ~ /^http=/) {
          split($i, part, "=")
          http_status=part[2]+0
        } else if ($i ~ /^worker_status=/) {
          split($i, part, "=")
          worker_status=part[2]+0
        }
      }
      if (bytes > 0 && worker_status == 0 && http_status >= 200 && http_status < 400) {
        successful_transfers++
        successful_bytes+=bytes
      }
    }
    END {printf "%d %d\n", successful_transfers+0, successful_bytes+0}
  ' "$output_file"
}

download_worker_active() {
  local active_marker="$1"
  [[ -n "$active_marker" && -e "$active_marker" ]]
}

wait_for_download_worker() {
  local active_marker="$1"
  local output_file="$2"
  local deadline=$((SECONDS + 10))
  local transfer_count
  local transfer_bytes

  while ((SECONDS <= deadline)); do
    read -r transfer_count transfer_bytes < <(download_worker_summary "$output_file")
    if [[ -n "$active_marker" && -e "$active_marker" ]] && [[ "$transfer_count" =~ ^[1-9][0-9]*$ ]] && ((transfer_bytes > 0)); then
      return 0
    fi
    sleep 0.1
  done
  return 1
}

count_load_active_samples() {
  local input_file="$1"
  awk -F '\t' 'NF >= 11 && $11 == 1 {active++} END {print active+0}' "$input_file"
}

count_active_successful_samples() {
  local input_file="$1"
  awk -F '\t' 'NF >= 11 && $11 == 1 && $10 == 0 && $7 >= 200 && $7 < 400 {active_successful++} END {print active_successful+0}' "$input_file"
}

summarize_attempts() {
  local input_file="$1"
  local name="$2"

  awk -F '\t' '
    function sort_values(values, count, i, j, temporary) {
      for (i=1; i<=count; i++) {
        for (j=i+1; j<=count; j++) {
          if (values[j] < values[i]) {
            temporary=values[i]
            values[i]=values[j]
            values[j]=temporary
          }
        }
      }
    }
    function stats(values, count,  median, p95_index) {
      if (count == 0) return "count=0"
      sort_values(values, count)
      if (count % 2) {
        median=values[(count+1)/2]
      } else {
        median=(values[count/2]+values[count/2+1])/2
      }
      p95_index=int(count*0.95)
      if (p95_index < 1) p95_index=1
      if (p95_index > count) p95_index=count
      return sprintf("count=%d min=%.3fs median=%.3fs p95=%.3fs max=%.3fs", count, values[1], median, values[p95_index], values[count])
    }
    function count_above(values, count, threshold,  i, result) {
      result=0
      for (i=1; i<=count; i++) {
        if (values[i] > threshold) result++
      }
      return result
    }
    {
      if (NF < 11) next
      if ($2 > 0) dns[++dns_count]=$2
      if ($3 > 0) connect[++connect_count]=$3
      if ($4 > 0) tls[++tls_count]=$4
      if ($5 > 0) first[++first_count]=$5
      if ($6 > 0) total[++total_count]=$6

      curl_status=$10+0
      http_status=$7+0
      load_active=$11+0
      if (load_active == 1) loaded_active_samples++
      if (curl_status == 0 && http_status >= 200 && http_status < 400) {
        successful++
      } else {
        failures++
      }
    }
    END {
      print "  " name
      print "    DNS:        " stats(dns, dns_count)
      print "    TCP connect:" stats(connect, connect_count), "  >500ms=" count_above(connect, connect_count, 0.500), "  >1s=" count_above(connect, connect_count, 1.000)
      print "    TLS:        " stats(tls, tls_count)
      print "    first byte: " stats(first, first_count)
      print "    total:      " stats(total, total_count)
      printf "    successful=%d failed_or_timeout=%d loaded_active_samples=%d\n", successful+0, failures+0, loaded_active_samples+0
    }
  ' "name=$name" "$input_file"
}

run_ping() {
  local host="$1"
  local label="$2"
  local output_file="$3"

  [[ -n "$host" ]] || return 0
  if ping -c "$ping_count" "$host" >"$output_file" 2>&1; then
    printf 'ok' >/dev/null
  else
    printf 'ping failed' >>"$output_file"
  fi
}

show_ping_summary() {
  local host="$1"
  local label="$2"
  local output_file="$3"

  [[ -n "$host" ]] || return 0
  log "  $label ($host):"
  if grep -q 'packet loss\|packets received\|packet loss\|round-trip\|round trip' "$output_file" 2>/dev/null; then
    grep -E 'packets transmitted|packet loss|packets received|round-trip|round trip|min/avg/max' "$output_file" | tail -n 4 | sed 's/^/    /' | tee -a "$report_file"
  else
    tail -n 4 "$output_file" | sed 's/^/    /' | tee -a "$report_file"
  fi
}

nstat_snapshot() {
  nstat -az 2>/dev/null | awk '$1 ~ /^(TcpRetransSegs|TcpInSegs|TcpOutSegs|TcpExtTCPSynRetrans|TcpExtTCPTimeouts|TcpExtTCPFastRetrans|TcpExtTCPRetryTimeout|TcpExtTCPRenoFailures)$/ {print $1 "\t" $2}'
}

proc_tcp_snapshot() {
  awk '
    FNR % 2 == 1 {
      delete names
      for (i=2; i<=NF; i++) names[i]=$i
      next
    }
    FNR % 2 == 0 {
      for (i=2; i<=NF; i++) {
        if (names[i] ~ /(RetransSegs|InSegs|OutSegs|Timeout|Retry|SynRetrans)/) {
          print names[i] "\t" $i
        }
      }
    }
  ' /proc/net/snmp /proc/net/netstat 2>/dev/null
}

mac_tcp_snapshot() {
  netstat -s -p tcp 2>/dev/null | grep -Ei 'retrans|timeout|segment|connection|reset' | sed 's/^/  /'
}

counter_snapshot() {
  local output_file="$1"
  if command -v nstat >/dev/null 2>&1; then
    nstat_snapshot >"$output_file"
  elif [[ -r /proc/net/snmp && -r /proc/net/netstat ]]; then
    proc_tcp_snapshot >"$output_file"
  elif command -v netstat >/dev/null 2>&1 && [[ "$(uname -s)" == 'Darwin' ]]; then
    mac_tcp_snapshot >"$output_file"
  else
    printf 'unavailable\n' >"$output_file"
  fi
}

counter_value() {
  local snapshot_file="$1"
  local name="$2"
  awk -F '\t' -v name="$name" '$1==name {print $2; exit}' "$snapshot_file"
}

counter_delta() {
  local name="$1"
  local before_file="$2"
  local after_file="$3"
  local before_value
  local after_value

  before_value=$(counter_value "$before_file" "$name")
  after_value=$(counter_value "$after_file" "$name")
  if [[ "$before_value" =~ ^[0-9]+([.][0-9]+)?$ && "$after_value" =~ ^[0-9]+([.][0-9]+)?$ ]]; then
    awk -v before="$before_value" -v after="$after_value" 'BEGIN {printf "%.0f", after-before}'
  else
    printf 'n/a'
  fi
}

interface_snapshot() {
  local output_file="$1"
  if [[ -n "$interface_name" && -r "/sys/class/net/$interface_name" ]] && command -v ip >/dev/null 2>&1; then
    ip -s link show dev "$interface_name" >"$output_file" 2>&1
  elif [[ -n "$interface_name" ]] && [[ "$(uname -s)" == 'Darwin' ]] && command -v netstat >/dev/null 2>&1; then
    netstat -I "$interface_name" -b -n >"$output_file" 2>&1
  else
    printf 'Interface counters unavailable for %s\n' "${interface_name:-unknown}" >"$output_file"
  fi
}

run_dns_samples() {
  [[ -n "$dns_host" ]] || return 0

  section 'DNS/RESOLUTION COLD CHECK'
  local attempt
  local dns_status
  local output_file="$result_dir/dns-samples.tsv"
  : >"$output_file"
  log "  Host: $dns_host"
  for ((attempt = 1; attempt <= 5; attempt++)); do
    if curl --noproxy '*' --ipv4 --insecure --silent --show-error \
      --max-time "$timeout" \
      --header 'Connection: close' \
      --output /dev/null \
      --write-out "${attempt}\t%{time_namelookup}\t%{time_connect}\t%{time_starttransfer}\t%{time_total}\t%{http_code}\t%{remote_ip}" \
      "https://${dns_host}/?network-latency-dns=${attempt}" >>"$output_file" 2>>"$result_dir/curl-errors.txt"; then
      dns_status=0
    else
      dns_status=$?
    fi
    printf '\t%s\n' "$dns_status" >>"$output_file"
  done
  awk -F '\t' '{printf "    attempt=%d dns=%.3fs connect=%.3fs first_byte=%.3fs total=%.3fs http=%s remote=%s curl_status=%d\n", $1,$2,$3,$4,$5,$6,$7,$8}' "$output_file" | tee -a "$report_file"
}

detect_route

section 'ENVIRONMENT'
log "  Label: $label"
log "  UTC: $(date -u +%Y-%m-%dT%H:%M:%SZ)"
log "  Host: $(uname -n 2>/dev/null || hostname)"
log "  OS: $(uname -srm)"
log "  Public ping host: $public_host"
log "  Fresh-connection URL: $connect_url"
log "  Download URL: $download_url"
log "  Download range: $download_range"
log "  Attempts per round: $attempts"
log "  Loaded rounds: $rounds"
log "  Report: $report_file"

section 'ROUTE'
log "  Route lookup: ${route_line:-unavailable}"
log "  Interface: ${interface_name:-unknown}"
log "  Gateway override/resolution: ${gateway:-unknown}"
log "  Optional upstream: ${upstream:-not set}"

if [[ -n "$interface_name" ]]; then
  interface_before="$result_dir/interface-before.txt"
  interface_after="$result_dir/interface-after.txt"
  interface_snapshot "$interface_before"
  log "  Interface snapshot: $interface_before"
fi

section 'TCP COUNTERS BEFORE'
counters_before="$result_dir/tcp-counters-before.txt"
counter_snapshot "$counters_before"
if grep -qv '^unavailable$' "$counters_before" 2>/dev/null; then
  sed 's/^/  /' "$counters_before" | tee -a "$report_file"
else
  log '  unavailable'
fi

run_dns_samples

section 'IDLE BASELINE'
idle_attempts="$result_dir/idle-attempts.tsv"
run_attempts "$idle_attempts" 'idle'
summarize_attempts "$idle_attempts" 'Idle fresh-connection attempts' | tee -a "$report_file"

idle_public="$result_dir/idle-ping-public.txt"
idle_gateway="$result_dir/idle-ping-gateway.txt"
idle_upstream="$result_dir/idle-ping-upstream.txt"
run_ping "$public_host" 'public' "$idle_public"
run_ping "$gateway" 'gateway' "$idle_gateway"
run_ping "$upstream" 'upstream' "$idle_upstream"
show_ping_summary "$public_host" 'public ping' "$idle_public"
show_ping_summary "$gateway" 'gateway ping' "$idle_gateway"
show_ping_summary "$upstream" 'upstream ping' "$idle_upstream"

section 'LOADED ROUNDS'
for ((round = 1; round <= rounds; round++)); do
  log "  Round $round/$rounds"

  loaded_attempts="$result_dir/round-${round}-attempts.tsv"
  download_output="$result_dir/round-${round}-download.txt"
  download_marker="$result_dir/round-${round}-download.marker"
  download_active_marker="$result_dir/round-${round}-download.active"
  public_ping_output="$result_dir/round-${round}-ping-public.txt"
  gateway_ping_output="$result_dir/round-${round}-ping-gateway.txt"
  upstream_ping_output="$result_dir/round-${round}-ping-upstream.txt"

  public_ping_pid=''
  gateway_ping_pid=''
  upstream_ping_pid=''

  if [[ -n "$public_host" ]]; then
    run_ping "$public_host" 'public loaded ping' "$public_ping_output" &
    public_ping_pid=$!
  fi
  if [[ -n "$gateway" ]]; then
    run_ping "$gateway" 'gateway loaded ping' "$gateway_ping_output" &
    gateway_ping_pid=$!
  fi
  if [[ -n "$upstream" ]]; then
    run_ping "$upstream" 'upstream loaded ping' "$upstream_ping_output" &
    upstream_ping_pid=$!
  fi

  : >"$download_marker"
  run_download_worker "$download_marker" "$download_active_marker" "$download_output" &
  download_pid=$!
  background_pids+=("$download_pid")

  if wait_for_download_worker "$download_active_marker" "$download_output"; then
    log "    Download worker: active and successful"
  else
    log "    Download worker: UNVALIDATED (no active successful transfer)"
  fi

  run_attempts "$loaded_attempts" "loaded-$round" "$download_active_marker"

  rm -f "$download_marker"
  kill "$download_pid" 2>/dev/null || true
  wait "$download_pid" 2>/dev/null || true
  [[ -n "$public_ping_pid" ]] || public_ping_pid=''
  if [[ -n "$public_ping_pid" ]]; then
    wait "$public_ping_pid" 2>/dev/null || true
  fi
  if [[ -n "$gateway_ping_pid" ]]; then
    wait "$gateway_ping_pid" 2>/dev/null || true
  fi
  if [[ -n "$upstream_ping_pid" ]]; then
    wait "$upstream_ping_pid" 2>/dev/null || true
  fi
  read -r download_transfers download_bytes < <(download_worker_summary "$download_output")
  load_active_samples=$(count_load_active_samples "$loaded_attempts")
  load_successful_samples=$(count_active_successful_samples "$loaded_attempts")
  log "    Download: successful_transfers=$download_transfers successful_bytes=$download_bytes"
  log "    Load coverage: active_samples=$load_active_samples successful_active_samples=$load_successful_samples"
  if [[ "$download_transfers" =~ ^[1-9][0-9]*$ ]] && ((load_active_samples > 0)); then
    summarize_attempts "$loaded_attempts" 'Loaded fresh-connection attempts' | sed 's/^/  /' | tee -a "$report_file"
  else
    summarize_attempts "$loaded_attempts" 'LOADED (UNVALIDATED: no active successful download)' | sed 's/^/  /' | tee -a "$report_file"
  fi

  show_ping_summary "$public_host" 'public ping' "$public_ping_output"
  show_ping_summary "$gateway" 'gateway ping' "$gateway_ping_output"
  show_ping_summary "$upstream" 'upstream ping' "$upstream_ping_output"
done

section 'TCP COUNTERS AFTER'
counters_after="$result_dir/tcp-counters-after.txt"
counter_snapshot "$counters_after"
if grep -qv '^unavailable$' "$counters_after" 2>/dev/null; then
  sed 's/^/  /' "$counters_after" | tee -a "$report_file"
else
  log '  unavailable'
fi

if command -v nstat >/dev/null 2>&1; then
  section 'TCP COUNTER DELTAS'
  log "  SYN retransmits: +$(counter_delta TcpExtTCPSynRetrans "$counters_before" "$counters_after")"
  log "  retransmitted segments: +$(counter_delta TcpRetransSegs "$counters_before" "$counters_after")"
  log "  TCP timeouts: +$(counter_delta TcpExtTCPTimeouts "$counters_before" "$counters_after")"
  log "  TCP fast retransmits: +$(counter_delta TcpExtTCPFastRetrans "$counters_before" "$counters_after")"
fi

if [[ -n "$interface_name" ]]; then
  interface_snapshot "$interface_after"
  section 'INTERFACE COUNTERS AFTER'
  sed 's/^/  /' "$interface_after" | tee -a "$report_file"
fi

section 'OUTPUT'
log "  $result_dir"
trap - EXIT
