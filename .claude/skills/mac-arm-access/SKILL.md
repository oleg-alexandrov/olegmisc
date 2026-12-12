---
name: mac-arm-access
description: >-
  How neon (NASA MacBook, on the Cisco VPN) and other boxes reach mac_arm (home Mac mini
  behind a Comcast router) - the two routes (ssh mac_arm via the pfe reverse tunnel, ssh
  mac_arm_direct via a home-router UPnP port forward), why the two Macs cannot see each
  other on the same desk, the sshd lockdown, the hourly launchd UPnP refresh and its
  multicast trap, troubleshooting, and the options considered and rejected (ngrok,
  Tailscale, cable), and mac_arm as the backdoor hub to pfe and l1 when neon's VPN drops.
  Load when neon's VPN drops or l1/pfx is unreachable from neon, when ssh to mac_arm
  fails, when changing how mac_arm is reached,
  or when touching the router forward, mac_arm's sshd config, or the upnpforward agent.
---

# Reaching mac_arm (home Mac mini)

Summary lives in [[machines-tools]]. This skill is the detail for surgery. Set up
2026-12-11.

## Topology

- neon: NASA MacBook, on home Wi-Fi (192.168.0.142) but on the NASA Cisco Secure Client
  VPN (utun4, egress 156.68.x.x). Oleg is not admin on neon.
- mac_arm: home Mac mini, LAN 192.168.0.169 (en0), behind a TP-Link router (192.168.0.1,
  MiniUPnPd 1.8, UPnP on). Comcast public IP 71.198.63.254 (dynamic, no CGNAT: the
  router's UPnP ExternalIPAddress equals `curl ifconfig.me` on mac_arm).
- l1 is inside NASA. mac_arm is never on the VPN and cannot reach l1.

## Why the two Macs cannot talk on the desk

The Cisco profile has `<LocalLanAccess UserControllable="false">false` (NASA policy,
locked). The VPN routes 192.168.0/24 into the tunnel and filters it: neon cannot ping the
router or mac_arm even with `ping -b en0`, and mac_arm cannot reach neon either. A
Thunderbolt/Ethernet cable most likely hits the same tunnel-all filter (not tested). So
with the VPN up, the only paths leave the house and come back.

## Route 1: `ssh mac_arm` (pfe reverse tunnel)

neon -> l1 (VPN) -> pfx (l1's localhost:6078, l1's tunnel to pfe25) -> pfe25
localhost:3079 -> mac_arm:22. mac_arm opens the -R 3079 tunnel with `~/bin/tunnel.sh`
(needs a SecurID passcode from Oleg to restart). The 3079 listener binds only to
127.0.0.1 on the pfe node, so probe with `nc -z localhost 3079` or `ss -ltn` ON that node
(probing `pfe25:3079` by hostname gives a false "closed"). The path can hiccup: a
"Connection timed out during banner exchange" once cleared on retry minutes later.
Tunnel watchdog and more: [[machines-tools]].

## Route 2: `ssh mac_arm_direct` (router port forward)

neon's traffic exits NASA to the internet and comes back to the home WAN IP, which the VPN
allows. Pieces:

- Router: UPnP mapping external 40022/TCP -> 192.168.0.169:22, description
  `mac_arm_ssh`, made from mac_arm's shell with no router password:
  `upnpc -i -e mac_arm_ssh -a 192.168.0.169 22 40022 TCP 0` (miniupnpc from brew,
  `/opt/homebrew/bin/upnpc`). `-i` is required: this TP-Link reports its IGD as
  "not connected?" (GetStatusInfo fails), and upnpc refuses it otherwise. `upnpc -i -l`
  lists mappings and the WAN IP.
- neon `~/.ssh/config` block `Host mac_arm_direct`: HostName 71.198.63.254, Port 40022,
  HostKeyAlias mac_arm, plus `PKCS11Provider none` / `IdentityFile ~/.ssh/id_rsa` /
  `IdentitiesOnly yes` (else the Jamf PIV badge key prompts "pin required").
- mac_arm sshd lockdown: `/etc/ssh/sshd_config.d/050-lockdown.conf` (copy in
  `files/050-lockdown.conf`). Key-only (PasswordAuthentication and
  KbdInteractiveAuthentication no, since macOS has UsePAM yes), PermitRootLogin no,
  `AllowUsers` from 127.0.0.1/::1 (the pfe tunnel arrives as localhost, so dropping these
  locks out route 1), 192.168.0.*, and 156.68.* (NASA egress). The `050-` prefix sorts
  ahead of macOS's `100-macos.conf`, and sshd keeps the first value. macOS starts sshd per
  connection, so no restart is needed. Installing needs sudo, which Oleg runs via
  `! ssh -t mac_arm 'sudo install -m 644 -o root -g wheel /tmp/050-lockdown.conf
  /etc/ssh/sshd_config.d/050-lockdown.conf && sudo /usr/sbin/sshd -t'` (sudo's cached
  credential is per-tty, so it never carries into Claude's ssh session). Check:
  `ssh -o PubkeyAuthentication=no localhost` on mac_arm must give
  `Permission denied (publickey)`.
- Hourly refresh: launchd agent `com.oalexan1.upnpforward`
  (`~/Library/LaunchAgents/com.oalexan1.upnpforward.plist`, copy in `files/`) runs
  `~/bin/upnp_forward.sh` at load and every 3600 s. It re-adds the mapping to mac_arm's
  current LAN IP (deleting a conflicting old-IP mapping first), so it survives a router
  reboot or a DHCP change. Log `~/.ssh/upnp_forward.log` (one line per run, trimmed to
  500). Exit code is nonzero on failure.

## mac_arm as the fallback hub when neon's VPN drops

With the VPN down, neon is a plain home-LAN machine, so the Cisco filter is gone and
`ssh mac_arm_lan` (192.168.0.169, port 22) reaches mac_arm directly. From mac_arm, its own
`pfx` (localhost:3102, its tunnel to pfe25) and `l1` (pfx then pfe25 localhost:5955, l1's
reverse tunnel) aliases need no SecurID passcode while the tunnels are up. Tested
2026-12-11: mac_arm -> pfe25 and mac_arm -> pfe25 -> lunokhod1 both work. So the
VPN-down route is neon -> mac_arm_lan -> pfx or l1. Not yet tested with the VPN actually
down (`mac_arm_lan` can only work then). `mac_arm_direct` (public IP) may also work from
inside the LAN if the router does hairpin NAT, but that is unverified, so use the LAN entry.
The hub fails only if mac_arm, its pfe tunnel (needs a passcode to restart), l1's pfe
tunnel, or Comcast/home power goes down. Each is rarer than a VPN drop. A DHCP
reservation for mac_arm on the router keeps 192.168.0.169 fixed (not done yet).

## The launchd multicast trap

Run from an ssh session, `upnpc` discovery works. Run from launchd, it fails with
"No IGD UPnP Device found": macOS blocks multicast SSDP for background jobs, while unicast
to the router (nc, curl, `upnpc -u URL`) works fine. The router's description URL path is
randomized at boot (`http://192.168.0.1:1900/qyyjn/rootDesc.xml` on 2026-12-11), so it
cannot be hard-coded. The script sends the SSDP M-SEARCH UNICAST to the gateway's port
1900 with python, reads LOCATION, and passes it as `upnpc -u`. To test anything under
launchd, use `launchctl submit -l NAME -- /bin/bash /tmp/x.sh`, then `launchctl remove
NAME`. Rerun the real agent with `launchctl kickstart -k gui/$(id -u)/com.oalexan1.upnpforward`.

## Troubleshooting route 2

1. `tail ~/.ssh/upnp_forward.log` on mac_arm (reach it via route 1).
2. `upnpc -i -l` on mac_arm: is the 40022 mapping there, to the right LAN IP, and what is
   ExternalIPAddress?
3. If the WAN IP changed, update HostName in neon's `mac_arm_direct` block (and l1's, if
   one is ever added). A free DDNS name on the router would remove this step.
4. If NASA's egress range changes from 156.68.*, sshd refuses neon on route 2 (route 1
   still works, it arrives as localhost). Check `curl ifconfig.me` on neon and update
   AllowUsers.
5. If UPnP gets turned off on the router, add a manual forward in its web UI (Oleg, router
   password) and disable the agent with `launchctl bootout`.

## Considered and rejected

- ngrok: free tier TCP needs card verification, a random address that changes on agent
  restart, and only a one-time $5 credit at $0.02 per active hour. A usable fixed address
  is Hobbyist, $10/month. Not worth it with a real public IP.
- Tailscale / Cloudflare Tunnel: need a client on neon (not admin, NASA policy).
- Dropping the VPN: works (same LAN) but is not practical day to day.
