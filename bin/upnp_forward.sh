#!/bin/bash
# Keep a home-router UPnP port forward pointing at this Mac's ssh.
# Run hourly by launchd on mac_arm (com.oalexan1.upnpforward). It
# re-adds the mapping, which survives a router reboot or a LAN IP change.

ext_port=40022
int_port=22
desc=mac_arm_ssh
upnpc=/opt/homebrew/bin/upnpc
log=$HOME/.ssh/upnp_forward.log

ip=$(ipconfig getifaddr en0)
[ -z "$ip" ] && ip=$(ipconfig getifaddr en1)
if [ -z "$ip" ]; then
  echo "$(date '+%F %T') no LAN IP" >> "$log"
  exit 1
fi

# Multicast discovery is blocked for launchd jobs, so ask the router
# directly (unicast SSDP) for its description URL, which changes on reboot.
gw=$(route -n get default | awk '/gateway:/ {print $2}')
url=$(/usr/bin/python3 - "$gw" <<'EOF'
import socket, sys
msg = ('M-SEARCH * HTTP/1.1\r\nHOST: 239.255.255.250:1900\r\n'
       'MAN: "ssdp:discover"\r\nMX: 1\r\n'
       'ST: urn:schemas-upnp-org:device:InternetGatewayDevice:1\r\n\r\n')
s = socket.socket(socket.AF_INET, socket.SOCK_DGRAM)
s.settimeout(3)
s.sendto(msg.encode(), (sys.argv[1], 1900))
try:
  data = s.recv(4096).decode(errors='replace')
except socket.timeout:
  sys.exit(1)
for line in data.splitlines():
  if line.lower().startswith('location:'):
    print(line.split(':', 1)[1].strip())
EOF
)
if [ -z "$url" ]; then
  echo "$(date '+%F %T') $ip no SSDP reply from router $gw" >> "$log"
  exit 1
fi

# The -i flag is needed: this TP-Link reports its IGD as "not connected".
out=$($upnpc -i -u "$url" -e "$desc" -a "$ip" "$int_port" "$ext_port" TCP 0 2>&1)
if ! echo "$out" | grep -q "is redirected to internal $ip:$int_port"; then
  # A mapping to an old LAN IP conflicts. Remove it and try once more.
  $upnpc -i -u "$url" -d "$ext_port" TCP > /dev/null 2>&1
  out=$($upnpc -i -u "$url" -e "$desc" -a "$ip" "$int_port" "$ext_port" TCP 0 2>&1)
fi

line=$(echo "$out" | grep -E "is redirected|failed|No IGD" | tr '\n' ' ')
echo "$(date '+%F %T') $ip $line" >> "$log"
tail -n 500 "$log" > "$log.tmp" && mv "$log.tmp" "$log"
echo "$out" | grep -q "is redirected to internal $ip:$int_port"
