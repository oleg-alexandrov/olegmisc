#!/bin/bash
# tunnel.sh - SSH tunnel setup for Mac <-> pfx (NAS) <-> lunokhod1

# Establishes a VPN-free path from Mac to lunokhod1 via a NAS pfe node. Run this
# script with no arguments on l1 first, then on Mac. Both tunnels must be active
# for the full chain to work: Mac -> pfx -> l1.

# SecurID caching: ~/.ssh/config sets ControlPersist yes on the sfe host, so one
# SecurID passcode opens a persistent sfe master that all later hops (pfx, pfe,
# lfe, athfe01) reuse with no prompt until reboot or a network drop. Reset a stale
# master with: ssh -O exit sfe

# NAS password auto-fill: sfe asks "Password:" then "Enter PASSCODE:". This
# script exports SSH_ASKPASS=~/bin/nas_askpass.sh, which answers the password
# from ~/.muttrc. The SecurID passcode from the RSA app is still typed by hand.
# Outside this script: alias nas='SSH_ASKPASS=~/bin/nas_askpass.sh
#   SSH_ASKPASS_REQUIRE=force ssh'
# Set NAS_ASKPASS=0 to get the plain prompts.

# The chain:
#   Mac --> pfx (pfe25) --> lunokhod1

#   l1 creates an outbound SSH to pfx with -R (reverse tunnel), so pfx
#   can reach l1 through the already-established connection. No inbound
#   firewall rules needed on l1.

#   Mac creates an outbound SSH to pfx with -L (forward tunnels), so
#   Mac can reach both pfx and l1 through pfx.

# Why this works without VPN:
#   l1 can SSH outbound to NAS (allowed by NDC firewall).
#   Mac can SSH to NAS (via the internet, through sfe gateway).
#   The reverse tunnel from l1 to pfx allows pfx to connect back to l1
#   over the existing outbound SSH connection. No new inbound connection
#   to l1 is created, so the NDC firewall is not involved.

# IMPORTANT: pfe vs pfx
#   "pfe" is a load-balanced relay that lands you on pfe21, pfe22, etc.
#   Reverse tunnels live on ONE specific node. If you SSH to "pfe" and
#   land on a different node, localhost:PORT won't work. We use "pfx"
#   as our alias for pfe25. All machines must use the SAME node.

# Auth setup (one-time):
#   The reverse tunnel terminates at l1's sshd, so the connecting side
#   (pfx or Mac) needs a key that l1's authorized_keys accepts.
#   Copy l1's public key to pfx and Mac:
#     ssh-copy-id pfx                    # pfx/pfe share /home6 authorized_keys
#     ssh pfx "ssh -p 3079 oalexan1@localhost 'cat >> ~/.ssh/authorized_keys'" \
#       < ~/.ssh/id_rsa.pub              # mac_arm (via pfx tunnel)
#   If l1's key is regenerated, repeat the mac_arm step (pfx picks it up
#   automatically since /home6 is shared across NAS login/compute nodes).
#
#   Note: sfe uses keyboard-interactive (RSA token), not pubkey. The tunnel
#   must be established from an interactive terminal. See tunnel_notes.sh.

# SSH keep alive setup:
#   ServerAliveInterval 60 + ServerAliveCountMax 300 (in ~/.ssh/config
#   Host * block) keeps the tunnel alive for up to 5 hours of network
#   interruption. The tunnel can live for days/weeks as long as neither
#   machine reboots and no admin kills the sshd process.

# Port assignments:
#   5955 - l1's sshd exposed on pfx (reverse tunnel from l1)
#   6078 - pfx's sshd exposed on l1 (forward tunnel from l1)
#   3102 - pfx's sshd exposed on Mac (forward tunnel from Mac)
#   3079 - Mac's sshd exposed on pfx (reverse tunnel from Mac)
#   5009 - nasa_mac's sshd exposed on l1 (reverse tunnel from nasa_mac)
#   6079 - pfx's sshd exposed on nasa_mac (forward tunnel from nasa_mac)
#
# NASA work Mac (nasa_mac, hostname neon): it is on the NASA VPN, so like l1
# it connects to l1 and to pfx directly (pfx through sfe, needs SecurID). From
# l1 use "ssh nasa_mac" (localhost:5009). From mac_arm use "ssh nasa_mac" with
# "ProxyJump l1". neon's ~/.ssh/config needs the sfe and *.nas.nasa.gov blocks.
#
# SSH config note for l1:
#   mac_arm lives on pfx (port 3079), not on l1. So l1's ~/.ssh/config
#   needs "ProxyJump pfx" and Port 3079 in the mac_arm entry to chain
#   through pfx. Without ProxyJump, ssh mac_arm from l1 won't work.
#
# Usage: bash ~/bin/tunnel.sh
#   Or with port overrides: L1_SSHD_ON_PFX=5960 bash ~/bin/tunnel.sh
#
# Athfe fallback (Mac only): when pfe is down (e.g. monthly patching), run
#   USE_ATHFE=1 bash ~/bin/tunnel.sh
# to skip the tunnel and point Host pfx at athfe01.nas.nasa.gov:22 directly.
# pfe and athfe share the NAS filesystem, so all rsync/ssh paths in scripts
# still resolve to the same files. Re-run plain `bash ~/bin/tunnel.sh` to
# restore the normal tunnel route once pfe is back.

# Port assignments (single source of truth)
# Override any of these with environment variables before running.
L1_SSHD_ON_PFX=${L1_SSHD_ON_PFX:-5955}
L1_TO_PFX=${L1_TO_PFX:-6078}
MAC_SSHD_ON_PFX=${MAC_SSHD_ON_PFX:-3079}
MAC_TO_PFX=${MAC_TO_PFX:-3102}
NASA_MAC_SSHD_ON_L1=${NASA_MAC_SSHD_ON_L1:-5009}
NASA_MAC_TO_PFX=${NASA_MAC_TO_PFX:-6079}
L1_HOST=lunokhod1.ndc.nasa.gov

# pfx = our specific pfe node. All tunnels go here. Don't use generic "pfe".
# When that node is down, pick another on all machines, e.g. PFX_HOST=pfe21.nas.nasa.gov.
PFX_HOST=${PFX_HOST:-pfe25.nas.nasa.gov}

# Keep tunnels alive. ServerAliveInterval 60 + CountMax 120 tolerates ~2h of network
# disruption before giving up (the old CountMax 3 tore the tunnel down after only ~90s, so a
# brief blip killed it with nothing to restart it). TCPKeepAlive adds OS-level dead-peer
# detection; ExitOnForwardFailure makes ssh exit cleanly if a forward port cannot bind.
SSH_ALIVE="-o ServerAliveInterval=60 -o ServerAliveCountMax=120 -o TCPKeepAlive=yes -o ExitOnForwardFailure=yes"

# Fill the NAS password from ~/.muttrc (see the header). The sfe block in
# ~/.ssh/config sets NumberOfPasswordPrompts 1, so a stale password is tried
# once and cannot lock the account.
if [ "${NAS_ASKPASS:-1}" = "1" ] && [ -x ~/bin/nas_askpass.sh ]; then
  export SSH_ASKPASS=~/bin/nas_askpass.sh SSH_ASKPASS_REQUIRE=force
fi

HOST=$(hostname)

# Debug logs for tunnel drops. ssh -E logs carry no timestamps, so a dated
# header marks each start, and the log mtime marks the last event (the drop).
TUNNEL_LOG=~/.ssh/tunnel_$(hostname -s).log
PROXY_LOG=~/.ssh/tunnel_$(hostname -s)_proxy.log
for f in "$TUNNEL_LOG" "$PROXY_LOG"; do
  echo "=== tunnel.sh start $(date '+%Y-%m-%d %H:%M:%S %Z') PFX_HOST=$PFX_HOST" >> "$f"
done
LOG_OPTS=(-E "$TUNNEL_LOG" -o LogLevel=VERBOSE)

# The tunnel gets its own sfe connection (ControlPath none), not the shared
# sfe master, so a master drop does not take the tunnel down with it. This
# costs one SecurID passcode per tunnel start.
NAS_PROXY=(-o "ProxyCommand=ssh -S none -E $PROXY_LOG -o LogLevel=VERBOSE -oKexAlgorithms=+diffie-hellman-group1-sha1 -c aes128-ctr -m hmac-sha2-256 -ax -oCompression=no sfe ssh-proxy %h")

kill_port() {
  local port=$1
  local pids
  pids=$(lsof -ti :$port 2>/dev/null)
  if [ -n "$pids" ]; then
    echo "Killing stale processes on port $port (PIDs: $pids)"
    echo "$pids" | xargs kill 2>/dev/null
    sleep 1
  fi
}

update_remote_port() {
  # Usage: update_remote_port <ssh_target> <host_alias> <port>
  # Uses set_port.py on the remote machine to update its ~/.ssh/config
  local target=$1
  local alias=$2
  local port=$3
  echo "Updating $alias=$port on $target"
  ssh "$target" "python3 ~/bin/set_port.py $alias $port" 2>/dev/null ||
    ssh "$target" "python ~/bin/set_port.py $alias $port" 2>/dev/null ||
    echo "Warning: could not update port on $target"
}

case "$HOST" in
  *Mac-mini*|*Olegs-Mac*)
    if [ "${USE_ATHFE:-0}" = "1" ]; then
      echo "Mac mini: athfe fallback mode (pfe assumed down)"
      echo "Pointing Host pfx at athfe01.nas.nasa.gov:22 directly. No tunnel."
      ~/bin/set_pfx_target.py athfe
      echo ""
      echo "Done. ssh pfx and rsync ... pfx:... now go to athfe01"
      echo "(same NAS filesystem as pfe). Mac<->l1 chain is NOT restored;"
      echo "wait for pfe to come back for that. To restore normal route:"
      echo "  bash ~/bin/tunnel.sh"
      exit 0
    fi

    echo "Mac mini: connecting to pfx"

    # Set up forward tunnel to pfx (so we can talk to pfx directly)
    # and reverse tunnel so pfx (and thus others) can reach us
    kill_port $MAC_TO_PFX

    echo "Connecting to $PFX_HOST and creating tunnels:"
    echo "  Local:  localhost:$MAC_TO_PFX -> pfx:22 (forward)"
    echo "  Local:  localhost:$L1_SSHD_ON_PFX -> pfx:$L1_SSHD_ON_PFX (forward, chains to l1)"
    echo "  Remote: pfx:$MAC_SSHD_ON_PFX -> Mac:22 (reverse)"

    ssh $PFX_HOST -N -f $SSH_ALIVE "${LOG_OPTS[@]}" "${NAS_PROXY[@]}" \
      -L ${MAC_TO_PFX}:127.0.0.1:22 \
      -L ${L1_SSHD_ON_PFX}:127.0.0.1:${L1_SSHD_ON_PFX} \
      -R ${MAC_SSHD_ON_PFX}:127.0.0.1:22

    if [ $? -ne 0 ]; then
      echo "ERROR: Failed to connect to pfx. Check your SSH keys and network."
      exit 1
    fi

    echo "Tunnels up. Updating ssh config on this machine."

    # Update local ssh config: pfx points to pfx via our forward tunnel.
    # Use set_pfx_target.py (not set_port.py) so Hostname is also restored
    # to localhost in case it was previously switched to athfe fallback.
    ~/bin/set_pfx_target.py tunnel $MAC_TO_PFX

    # Update pfx's config so it knows how to reach this Mac
    ssh pfx "python3 ~/bin/set_port.py mac_arm $MAC_SSHD_ON_PFX" 2>/dev/null

    # Set up l1 so Mac can reach it through pfx's reverse tunnel
    ~/bin/set_port.py l1 $L1_SSHD_ON_PFX

    echo ""
    echo "Done. Available connections:"
    echo "  ssh pfx       -> pfx ($PFX_HOST)"
    echo "  ssh l1        -> lunokhod1 (via pfx, needs l1 tunnels running)"
    echo ""
    echo "From pfx: ssh mac_arm -> this Mac (reverse tunnel)"
    echo ""
    echo "Note: 'l1' only works after running tunnel.sh on lunokhod1."
    ;;

  *lunokhod1*)
    echo "Lunokhod1: setting up reverse tunnel through pfx"

    echo "Connecting to $PFX_HOST and creating tunnels:"
    echo "  Reverse: pfx:$L1_SSHD_ON_PFX -> l1:22"
    echo "  Forward: localhost:$L1_TO_PFX -> pfx:22"

    kill_port $L1_TO_PFX

    ssh $PFX_HOST -N -f $SSH_ALIVE "${LOG_OPTS[@]}" "${NAS_PROXY[@]}" \
      -R ${L1_SSHD_ON_PFX}:127.0.0.1:22 \
      -L ${L1_TO_PFX}:127.0.0.1:22

    if [ $? -ne 0 ]; then
      echo "ERROR: Failed to connect to pfx. Check SSH keys and network."
      exit 1
    fi

    echo "Tunnels active on pfx ($PFX_HOST)."

    # Update local ssh config first so 'ssh pfx' uses the forward tunnel
    ~/bin/set_port.py pfx $L1_TO_PFX

    # Update pfx's ssh config via the forward tunnel (avoids second NAS auth)
    update_remote_port "pfx" l1 $L1_SSHD_ON_PFX

    echo ""
    echo "Done. From l1:"
    echo "  ssh pfx       -> pfx ($PFX_HOST) via forward tunnel"
    echo ""
    echo "From pfx ($PFX_HOST):"
    echo "  ssh l1"
    echo ""
    echo "From Mac (after running tunnel.sh on Mac):"
    echo "  ssh l1"
    ;;

  *neon*)
    echo "NASA work Mac: setting up reverse tunnel to l1 (needs the NASA VPN)"

    # The l1-side listener belongs to the previous tunnel process, if any.
    pkill -f "R ${NASA_MAC_SSHD_ON_L1}:" 2>/dev/null && sleep 1

    # A tunnel that died on this side (sleep, VPN drop) leaves its sshd on l1
    # holding the port. Such a -N session shows as a bare "sshd: <user>" (no
    # @pts or @notty). Kill it, but only if the port is still taken.
    ssh -o ConnectTimeout=15 $L1_HOST \
      "ss -tln | grep -q ':${NASA_MAC_SSHD_ON_L1} ' && pkill -u \$USER -f '^sshd: '\$USER' *\$' && echo '  Killed a stale tunnel sshd on l1' && sleep 1" \
      2>/dev/null

    echo "  Reverse: l1:$NASA_MAC_SSHD_ON_L1 -> nasa_mac:22"
    ssh $L1_HOST -N -f $SSH_ALIVE "${LOG_OPTS[@]}" \
      -R ${NASA_MAC_SSHD_ON_L1}:127.0.0.1:22

    if [ $? -ne 0 ]; then
      if tail -3 "$TUNNEL_LOG" | grep -q "remote port forwarding failed"; then
        echo "ERROR: l1 port $NASA_MAC_SSHD_ON_L1 is still taken by another sshd."
        echo "Find it on l1 with: pgrep -u $USER -a sshd"
      else
        echo "ERROR: Failed to connect to l1. Is the VPN up? Log: $TUNNEL_LOG"
      fi
      exit 1
    fi

    echo ""
    echo "Connecting to $PFX_HOST directly (VPN, via sfe):"
    echo "  Forward: localhost:$NASA_MAC_TO_PFX -> pfx:22"

    kill_port $NASA_MAC_TO_PFX

    ssh $PFX_HOST -N -f $SSH_ALIVE "${LOG_OPTS[@]}" "${NAS_PROXY[@]}" \
      -L ${NASA_MAC_TO_PFX}:127.0.0.1:22

    if [ $? -ne 0 ]; then
      echo "ERROR: Failed to connect to pfx. Check SecurID, keys, and the VPN."
      exit 1
    fi

    # Point Host pfx at the forward tunnel and drop any ProxyJump l1.
    ~/bin/set_pfx_target.py tunnel $NASA_MAC_TO_PFX

    echo ""
    echo "Done. From l1: ssh nasa_mac. From mac_arm: ssh nasa_mac (via l1)."
    echo "From here: ssh l1 directly, ssh pfx via the pfx tunnel,"
    echo "ssh mac_arm via pfx (needs tunnel.sh running on the Mac mini)."
    ;;

  *)
    echo "Unknown host: $HOST"
    echo "Expected hostname containing: Mac-mini, lunokhod1 or neon"
    echo "If this is a new machine, add a case for it in tunnel.sh."
    exit 1
    ;;
esac
