#send lines "text ~ regexp to wait for ~ seconds" from standard input to the console
export MSYS_NO_PATHCONV=1
here="$(cd "$(dirname "$0")" && pwd | sed 's|^/\([a-z]\)/|/mnt/\1/|')"
wsl -d Ubuntu -- python3 "$here/x.py"
