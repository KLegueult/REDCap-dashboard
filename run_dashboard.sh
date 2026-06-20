#!/bin/zsh

export PATH="/opt/homebrew/bin:/usr/local/bin:/usr/bin:/bin:/usr/sbin:/sbin"

APP_DIR="/Users/kevinlegueult/Documents/REDCap dashboard"
PORT=3838
URL="http://127.0.0.1:$PORT/"
RSCRIPT="/usr/local/bin/Rscript"

# 1. Redémarre l'application Shiny pour recalculer proprement
pkill -f "REDCap dashboard" 2>/dev/null

nohup "$RSCRIPT" -e "shiny::runApp('$APP_DIR', host = '127.0.0.1', port = $PORT, launch.browser = FALSE)" \
  > "$APP_DIR/shiny.log" 2>&1 &

sleep 2

# 2. Cherche un onglet Chrome déjà ouvert sur cette URL
#    Si trouvé : le recharge
#    Sinon : ouvre un nouvel onglet
osascript <<EOF
set targetUrl to "$URL"
set foundTab to false

tell application "Google Chrome"
    activate

    repeat with w in windows
        set tabIndex to 1
        repeat with t in tabs of w
            if (URL of t starts with targetUrl) then
                set active tab index of w to tabIndex
                set index of w to 1
                tell t to reload
                set foundTab to true
                exit repeat
            end if
            set tabIndex to tabIndex + 1
        end repeat

        if foundTab then exit repeat
    end repeat

    if not foundTab then
        make new window
        set URL of active tab of front window to targetUrl
    end if
end tell
EOF