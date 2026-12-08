# Sourced by OpenRC before invoking the original dhcpcd command.
start_pre() {
    trace=/run/corvus-dhcp-bench
    mkdir -p "$trace"
    date +%s.%N > "$trace/service-enter"
    cat /proc/uptime > "$trace/uptime"
    ip -o link show > "$trace/initial-links"
    LC_ALL=C TZ=UTC stdbuf -oL ip -timestamp monitor link address route > "$trace/netlink" 2>&1 &
    /opt/corvus-dhcp-bench/capture -i any -Z root -n -U -w "$trace/guest.pcap" \
        'arp or (udp and (port 67 or 68))' 2>"$trace/capture.log" &
    echo $! > "$trace/capture.pid"
    (
        initial=$(cksum </etc/resolv.conf 2>/dev/null || :)
        for attempt in $(seq 1 600); do
            current=$(cksum </etc/resolv.conf 2>/dev/null || :)
            if [ -n "$current" ] && [ "$initial" != "$current" ] &&
                grep -Eq '^nameserver[[:space:]]+[0-9]+\.' /etc/resolv.conf; then
                date +%s.%N > "$trace/dns"
                cp /etc/resolv.conf "$trace/resolv.conf"
                break
            fi
            sleep 0.1
        done
    ) &
    for attempt in $(seq 1 100); do
        grep -q 'listening on' "$trace/capture.log" && break
        sleep 0.01
    done
    date +%s.%N > "$trace/client-start"
}

start_post() {
    date +%s.%N > /run/corvus-dhcp-bench/service-return
}
