#!/bin/bash
# SSH_ASKPASS helper for the NAS sfe gateway, which asks "Password:" then
# "Enter PASSCODE:". The password comes from ~/.muttrc. The passcode (from the
# RSA SecurID app) is typed at the terminal and sent as is.
# Only prompts naming a nas.nasa.gov host get the NAS secrets. Other prompts
# are asked on the terminal as usual. Enabled in ~/.zshrc and by tunnel.sh.
# NAS_ASKPASS_LOG=file logs each prompt (never an answer). NAS_ASKPASS_TEST=1
# answers only the password and aborts at any other prompt.

prompt="$1"
rc="$HOME/.muttrc"
[ -n "$NAS_ASKPASS_LOG" ] && printf '%s\n' "$prompt" >> "$NAS_ASKPASS_LOG"

# Never hand the NAS password or PIN to a non-NAS host. Prompts look like
# "(oalexan1@sfe6.nas.nasa.gov) Password: ".
nas=0
[[ "$prompt" == *nas.nasa.gov* ]] && nas=1

case "$prompt" in
  *[Pp]assword*)
    if [ "$nas" = "0" ]; then
      printf '%s' "$prompt" > /dev/tty
      read -r -s ans < /dev/tty
      printf '\n' > /dev/tty
      printf '%s\n' "$ans"
      exit 0
    fi
    # The line is: "# Supercomp (Pleiades) <password>"
    pw=$(sed -n 's/^# Supercomp (Pleiades) //p' "$rc" | head -1)
    [ -z "$pw" ] && exit 1
    printf '%s\n' "$pw"
    ;;
  *PASSCODE*)
    [ -n "$NAS_ASKPASS_TEST" ] && exit 1
    [ "$nas" = "0" ] && exit 1
    printf '%s' "$prompt" > /dev/tty
    read -r -s code < /dev/tty
    printf '\n' > /dev/tty
    printf '%s\n' "$code"
    ;;
  *)
    [ -n "$NAS_ASKPASS_TEST" ] && exit 1
    printf '%s' "$prompt" > /dev/tty
    # Hide what is typed unless it is a yes/no question
    if [[ "$prompt" == *yes/no* ]]; then
      read -r ans < /dev/tty
    else
      read -r -s ans < /dev/tty
      printf '\n' > /dev/tty
    fi
    printf '%s\n' "$ans"
    ;;
esac
