#!/usr/bin/env bash
# Run the live server (https://games.clean5110.com) in the tmux session "hrf".
# Run it on the server, from the ~/hrf checkout:
#   ./live-server.sh start              start the server unless it is running
#   ./live-server.sh stop               stop the server
#   ./live-server.sh restart            stop, then start
#   ./live-server.sh deploy             check out origin/main, then restart
#   ./live-server.sh log                show the last lines of the server output
#   ./live-server.sh install-autostart  start the server after every reboot
#   ./live-server.sh auto-deploy        deploy the GitHub branch "deploy" if it moved
#   ./live-server.sh install-auto-deploy  run auto-deploy from cron every 2 minutes
#   ./live-server.sh install-backup     copy the games to the private GitHub repository
#   ./live-server.sh backup-sync        push the games copy, pull fixes (cron, every 5 minutes)
#   ./live-server.sh watchdog           restart the server if it stopped answering (cron, every 2 minutes)
#   ./live-server.sh install-watchdog   run the watchdog from cron (start does this too)
#   ./live-server.sh watchdog-off|on    pause or resume the watchdog
set -uo pipefail

# cron runs @reboot jobs with a minimal environment
export PATH="/usr/local/bin:/usr/bin:/bin:$PATH"

HRF_DIR="$(cd "$(dirname "$0")" && pwd)"
SESSION=hrf
PORT=443
URL="https://games.clean5110.com"
ARGS="../good-game-database ../haunt-roll-fail $URL $URL/hrf/ $PORT"
# How many commits of history the server keeps. Each commit carries the big built
# files, and full history filled the 45 GB disk (2026-12-15), so fetches stay shallow.
DEPTH=10
# Last commit of the deploy branch that auto-deploy handled
DEPLOYED="$HOME/hrf-deployed"
# Watchdog: state, its pause switch, and where it keeps what it saw before a restart
WATCHDOG_DIR="$HOME/hrf-watchdog"
WATCHDOG_OFF="$HOME/hrf-watchdog-off"
# Private repository the server copies the games to (player secrets included),
# its clone, and the deploy key that can write to it
BACKUP_REPO="${HRF_BACKUP_REPO:-git@github.com:guarantee418/hrf-games.git}"
BACKUP_DIR="$HOME/hrf-games"
BACKUP_KEY="$HOME/.ssh/hrf-games"

running() {
    tmux has-session -t "$SESSION" 2>/dev/null
}

start() {
    if running; then
        echo "Already running in tmux session $SESSION (use restart to restart it)"
        return
    fi

    # A login shell, so PATH and SBT_OPTS come from the profile and ~/.bashrc
    tmux new-session -d -s "$SESSION" -c "$HRF_DIR/good-game" "bash -l"
    tmux send-keys -t "$SESSION" "sbt \"run run $ARGS\"" Enter

    for i in $(seq 1 60); do
        if tmux capture-pane -pt "$SESSION" | grep -q "Started server"; then
            echo "Server started at $URL/play"
            install_watchdog > /dev/null 2>&1
            return
        fi
        sleep 5
    done

    echo "Server has not started after 5 minutes. Output:"
    log
    return 1
}

stop() {
    tmux kill-session -t "$SESSION" 2>/dev/null
    # The brackets keep pkill from matching this script's own command line
    pkill -f "hrf[.]gg[.]GoodGame"
    sleep 3
    echo "Server stopped"
}

log() {
    tmux capture-pane -pt "$SESSION" -S -200 | grep -v '^\s*$' | tail -40
}

# deploy [commit]: deploy origin/main, or the given commit
deploy() {
    local target="${1:-origin/main}"
    stop
    cd "$HRF_DIR"
    git fetch -q --depth=$DEPTH origin main
    # -f: builds on the server modify committed target/ files
    git checkout -q -f -B hrf "$target"
    git log --oneline -1
    # Run the checked-out version of this script, which may have changed
    exec "$HRF_DIR/live-server.sh" start
}

install_autostart() {
    local line="@reboot sleep 30 && $HRF_DIR/live-server.sh start >> $HOME/hrf-autostart.log 2>&1"

    if crontab -l 2>/dev/null | grep -qF "live-server.sh start"; then
        echo "Autostart is already installed:"
    else
        (crontab -l 2>/dev/null; echo "$line") | crontab -
        echo "Installed autostart:"
    fi

    crontab -l | grep -F "live-server.sh start"
}

stamp() {
    echo "$(date '+%Y-%m-%d %H:%M:%S') $*"
}

# Deploy the branch "deploy" when it points at a commit not handled yet.
# Pushing main to that branch on GitHub deploys it within 2 minutes:
#   git push origin origin/main:refs/heads/deploy
auto_deploy() {
    # One run at a time. -o: the lock is not inherited by the server that
    # deploy starts, so it is released when this run ends.
    if [ -z "${HRF_AUTO_DEPLOY_LOCKED:-}" ]; then
        HRF_AUTO_DEPLOY_LOCKED=1 exec flock -n -E 0 -o "$HOME/.hrf-auto-deploy.lock" "$HRF_DIR/live-server.sh" auto-deploy
    fi

    cd "$HRF_DIR"

    git ls-remote -q --exit-code --heads origin deploy > /dev/null
    case $? in
        0) ;;
        2) return 0 ;; # no deploy branch
        *) stamp "Could not reach GitHub"; return 0 ;;
    esac

    if ! git fetch -q --depth=$DEPTH origin main deploy; then
        stamp "git fetch failed"
        return 0
    fi

    local commit
    commit="$(git rev-parse origin/deploy)"

    if [ "$commit" = "$(cat "$DEPLOYED" 2>/dev/null)" ]; then
        return 0
    fi

    # Recorded first, so a commit that fails to start is not retried every 2 minutes
    echo "$commit" > "$DEPLOYED"

    # Only deploy what is already merged into main
    if ! git merge-base --is-ancestor "$commit" origin/main; then
        stamp "Not deploying $(git log --oneline -1 "$commit"): not on main"
        return 0
    fi

    # While the old version still runs, so this adds no downtime
    trim_git
    stamp "Deploying $(git log --oneline -1 "$commit")"
    deploy "$commit"
}

# Drops history older than the shallow fetches keep, and the leftovers of failed
# fetches. Without this, every deploy's built files stay on disk as loose objects.
# Run under the auto-deploy lock; it never touches the checked-out files.
trim_git() {
    git -C "$HRF_DIR" reflog expire --expire=now --all
    nice -n 19 git -C "$HRF_DIR" -c pack.threads=1 -c pack.windowMemory=512m gc -q --prune=now \
        || stamp "git gc failed"
}

install_auto_deploy() {
    local line="*/2 * * * * $HRF_DIR/live-server.sh auto-deploy >> $HOME/hrf-auto-deploy.log 2>&1"

    # Don't redeploy what the deploy branch points at right now
    if [ ! -f "$DEPLOYED" ] && git -C "$HRF_DIR" fetch -q --depth=$DEPTH origin deploy 2>/dev/null; then
        git -C "$HRF_DIR" rev-parse origin/deploy > "$DEPLOYED"
    fi

    if crontab -l 2>/dev/null | grep -qF "live-server.sh auto-deploy"; then
        echo "Auto-deploy is already installed:"
    else
        (crontab -l 2>/dev/null; echo "$line") | crontab -
        echo "Installed auto-deploy:"
    fi

    crontab -l | grep -F "live-server.sh auto-deploy"
}

# The server writes every game to $BACKUP_DIR each minute (good-game/Backup.scala)
# and applies the fixes committed to fixes/. This commits that copy, pulls new
# fixes and pushes. The server's files win any conflict.
backup_sync() {
    if [ -z "${HRF_BACKUP_LOCKED:-}" ]; then
        HRF_BACKUP_LOCKED=1 exec flock -n -E 0 "$HOME/.hrf-backup.lock" "$HRF_DIR/live-server.sh" backup-sync
    fi

    [ -d "$BACKUP_DIR/.git" ] || return 0
    cd "$BACKUP_DIR"

    cp "$HRF_DIR/good-game/games-README.md" README.md
    git add -A
    git diff --cached --quiet || git commit -q -m "Games $(date '+%Y-%m-%d %H:%M')"

    git ls-remote -q --exit-code --heads origin main > /dev/null 2>&1
    case $? in
        0)
            if ! git pull -q --rebase -X theirs origin main; then
                # Start from GitHub's version, keep the server's files, restore what only GitHub has
                git rebase --abort 2>/dev/null
                git reset -q origin/main
                git ls-files -z --deleted | xargs -0 -r git checkout --
                git add -A
                git diff --cached --quiet || git commit -q -m "Games $(date '+%Y-%m-%d %H:%M')"
                stamp "Pull did not merge cleanly; committed the server's copy on top of GitHub's"
            fi
            ;;
        2) ;; # empty repository: the push creates main
        *) stamp "Could not reach GitHub"; return 0 ;;
    esac

    git push -q origin HEAD:main || stamp "Push failed"
}

server_pid() {
    pgrep -f "hrf[.]gg[.]GoodGame" | head -1
}

# Answers at all (any HTTP status, even an error page or an expired certificate),
# asked on this machine so a network problem elsewhere is not taken for a freeze
answers() {
    local code
    code="$(curl -sk -o /dev/null -w '%{http_code}' --max-time 20 \
        --resolve "${URL#https://}:$PORT:127.0.0.1" "$URL/play" 2>/dev/null)"
    [ -n "$code" ] && [ "$code" != "000" ]
}

# Restarts the server when it stops answering. Guard rails:
# - paused while ~/hrf-watchdog-off exists (watchdog-off / watchdog-on)
# - never while a deploy runs (it shares auto-deploy's lock), nor in the
#   first 10 minutes after the server started (sbt builds and starts slowly)
# - leaves a stopped server alone (no tmux session: someone stopped it)
# - restarts only after 3 failed checks in a row (about 4 to 6 minutes)
# - at most 2 restarts in 6 hours; after that it only reports, so a server
#   that can't start (a bad deploy) isn't restarted over and over
# - before restarting it saves the server's log and a thread dump of the
#   frozen program to ~/hrf-watchdog and to watchdog/ in the games copy,
#   which backup-sync pushes to hrf-games, so every restart can be seen there
watchdog() {
    if [ -z "${HRF_WATCHDOG_LOCKED:-}" ]; then
        HRF_WATCHDOG_LOCKED=1 exec flock -n -E 0 -o "$HOME/.hrf-auto-deploy.lock" "$HRF_DIR/live-server.sh" watchdog
    fi

    [ -f "$WATCHDOG_OFF" ] && return 0
    mkdir -p "$WATCHDOG_DIR"
    local fails="$WATCHDOG_DIR/fails" restarts="$WATCHDOG_DIR/restarts"

    running || { rm -f "$fails"; return 0; }

    local pid age
    pid="$(server_pid)"
    if [ -n "$pid" ]; then
        age="$(ps -o etimes= -p "$pid" | tr -d ' ')"
        if [ "${age:-0}" -lt 600 ]; then
            rm -f "$fails"
            return 0
        fi
        if answers; then
            rm -f "$fails"
            return 0
        fi
    else
        # tmux is there but the server program isn't: it crashed, or sbt is
        # still building it. Count it as a failed check like a freeze.
        local session_age
        session_age=$(( $(date +%s) - $(tmux display -p -t "$SESSION" '#{session_created}' 2>/dev/null || date +%s) ))
        [ "$session_age" -lt 600 ] && { rm -f "$fails"; return 0; }
    fi

    local n=$(( $(cat "$fails" 2>/dev/null || echo 0) + 1 ))
    echo "$n" > "$fails"
    stamp "Check $n failed (server pid ${pid:-none})"
    [ "$n" -lt 3 ] && return 0

    local now cutoff recent
    now="$(date +%s)"
    cutoff=$(( now - 6 * 3600 ))
    recent="$(awk -v c="$cutoff" '$1 >= c' "$restarts" 2>/dev/null | wc -l)"

    # Given up: the report was written at the third failed check, once per streak
    [ "$recent" -ge 2 ] && [ "$n" -gt 3 ] && return 0

    local name="$(date -u '+%Y-%m-%d-%H%M%S')"
    local report="$WATCHDOG_DIR/$name.txt"
    {
        echo "Watchdog: the server did not answer $URL/play in $n checks in a row ($(date -u '+%Y-%m-%d %H:%M UTC'))."
        if [ "$recent" -ge 2 ]; then
            echo "Not restarting: it already restarted the server $recent times in the last 6 hours."
            echo "Look at the server by hand (live-server.sh log, restart)."
        fi
        echo
        echo "== uptime, memory, disk"
        uptime; free -h; df -h "$HOME"
        if [ -n "$pid" ]; then
            echo
            echo "== server process"
            ps -o pid,etime,pcpu,pmem,rss,nlwp,stat,cmd -p "$pid" | cut -c1-200
            echo
            echo "== thread dump"
            if command -v jcmd > /dev/null; then
                timeout 30 jcmd "$pid" Thread.print 2>&1 | head -3000
                timeout 30 jcmd "$pid" GC.heap_info 2>&1 | head -40
            else
                kill -3 "$pid"; sleep 5
                echo "(no jcmd: sent SIGQUIT, the dump is in the log below)"
            fi
        fi
        echo
        echo "== server log"
        tmux capture-pane -pt "$SESSION" -S -3000 | grep -v '^\s*$' | tail -1500
    } > "$report" 2>&1

    if [ -d "$BACKUP_DIR/.git" ]; then
        mkdir -p "$BACKUP_DIR/watchdog"
        cp "$report" "$BACKUP_DIR/watchdog/$name.txt"
    fi

    if [ "$recent" -ge 2 ]; then
        stamp "Not restarting: $recent restarts in the last 6 hours (report $report)"
        return 0
    fi

    echo "$now" >> "$restarts"
    rm -f "$fails"
    stamp "Restarting the server (report $report)"
    stop
    start
}

install_watchdog() {
    # Only on a server the check can see, so it never restarts a healthy one
    local i
    for i in 1 2 3 4 5 6; do answers && break; sleep 5; done
    if ! answers; then
        echo "Not installing the watchdog: the check can't reach $URL/play on this machine"
        return 1
    fi

    local line="*/2 * * * * $HRF_DIR/live-server.sh watchdog >> $HOME/hrf-watchdog.log 2>&1"

    if crontab -l 2>/dev/null | grep -qF "live-server.sh watchdog"; then
        echo "The watchdog is already installed:"
    else
        (crontab -l 2>/dev/null; echo "$line") | crontab -
        echo "Installed the watchdog:"
    fi

    crontab -l | grep -F "live-server.sh watchdog"
}

install_backup() {
    mkdir -p "$HOME/.ssh"

    if [ ! -f "$BACKUP_KEY" ]; then
        ssh-keygen -q -t ed25519 -N "" -C "hrf-server games backup" -f "$BACKUP_KEY"
    fi

    local ssh="ssh -i $BACKUP_KEY -o IdentitiesOnly=yes -o StrictHostKeyChecking=accept-new"

    if [ ! -d "$BACKUP_DIR/.git" ] && ! GIT_SSH_COMMAND="$ssh" git clone -q "$BACKUP_REPO" "$BACKUP_DIR"; then
        echo
        echo "Could not clone $BACKUP_REPO. Create it on GitHub as a PRIVATE"
        echo "repository, add this key under Settings > Deploy keys with"
        echo "\"Allow write access\" checked, then run install-backup again:"
        echo
        cat "$BACKUP_KEY.pub"
        return 1
    fi

    git -C "$BACKUP_DIR" config core.sshCommand "$ssh"
    git -C "$BACKUP_DIR" config user.name "HRF server"
    git -C "$BACKUP_DIR" config user.email "hrf-server@users.noreply.github.com"
    # An empty repository: commit to main
    git -C "$BACKUP_DIR" rev-parse -q --verify HEAD > /dev/null || git -C "$BACKUP_DIR" symbolic-ref HEAD refs/heads/main

    # The server checks this every minute, so no restart is needed
    echo "$BACKUP_DIR" > "$HRF_DIR/good-game/backup-dir"

    local line="*/5 * * * * $HRF_DIR/live-server.sh backup-sync >> $HOME/hrf-backup.log 2>&1"

    if crontab -l 2>/dev/null | grep -qF "live-server.sh backup-sync"; then
        echo "Backup sync is already installed:"
    else
        (crontab -l 2>/dev/null; echo "$line") | crontab -
        echo "Installed backup sync:"
    fi

    crontab -l | grep -F "live-server.sh backup-sync"
    echo "The games appear in $BACKUP_REPO within about 6 minutes."
}

case "${1:-}" in
    start) start ;;
    stop) stop ;;
    restart) stop; start ;;
    deploy) deploy "${2:-}" ;;
    log) log ;;
    install-autostart) install_autostart ;;
    auto-deploy) auto_deploy ;;
    install-auto-deploy) install_auto_deploy ;;
    install-backup) install_backup ;;
    backup-sync) backup_sync ;;
    watchdog) watchdog ;;
    install-watchdog) install_watchdog ;;
    watchdog-off) touch "$WATCHDOG_OFF"; echo "Watchdog paused (watchdog-on resumes it)" ;;
    watchdog-on) rm -f "$WATCHDOG_OFF"; echo "Watchdog resumed" ;;
    *)
        sed -n '2,16p' "$0" | sed 's/^# \{0,1\}//'
        exit 1
        ;;
esac
