#!/bin/bash
# Watch the mac_arm -> pfe reverse tunnel without touching it. Through the tunnel's
# own forward (localhost:3102 -> pfe sshd), check that pfe answers and that the
# reverse port 3079 listens there. After two failed checks in a row, email Oleg
# once; re-arm when it works again. Restarting the tunnel needs a SecurID passcode,
# so that stays manual (bash ~/bin/tunnel.sh). Run every 10 min by launchd.
# For a test, TUNNEL_WATCH_MAIL="sh -c cat" and TUNNEL_WATCH_PORT=<a dead port>.
LOG=$HOME/.ssh/tunnel_watch.log
STATE=$HOME/.ssh/tunnel_watch.state
MAIL=${TUNNEL_WATCH_MAIL:-/opt/homebrew/bin/msmtp}
PORT=${TUNNEL_WATCH_PORT:-3102}

ok=0
if ssh -o BatchMode=yes -o ConnectTimeout=30 -o HostKeyAlias=pfe25.nas.nasa.gov \
     -p $PORT oalexan1@localhost 'ss -ltn | grep -q ":3079 "' 2>/dev/null; then
  ok=1
fi

prev=$(cat "$STATE" 2>/dev/null)
now=$(date '+%Y-%m-%d %H:%M:%S %Z')
if [ $ok = 1 ]; then
  [ "$prev" != "up" ] && echo "$now up" >> "$LOG"
  echo up > "$STATE"
  exit 0
fi

case "$prev" in
  up|"") echo "$now first failed check" >> "$LOG"
         echo down1 > "$STATE" ;;
  down1) echo "$now down, emailing" >> "$LOG"
         echo down > "$STATE"
         {
           echo "Subject: mac_arm tunnel to pfe is down"
           echo
           echo "Two checks in a row failed at $now."
           echo "Restart on mac_arm: bash ~/bin/tunnel.sh (needs a SecurID passcode)."
           echo
           echo "Tunnel log (tail):"
           tail -5 "$HOME/.ssh/tunnel_$(hostname -s).log" 2>/dev/null
         } | $MAIL oleg.alexandrov@gmail.com ;;
  down) ;;
esac
exit 0
