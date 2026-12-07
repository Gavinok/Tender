# The jq half of scripts/logs and scripts/errors: turns `gcloud logging read
# --format json` entries into lines. Pick what to do with --arg mode:
#   lines   one line per entry, oldest first (input: an array of entries)
#   ids     the insertIds of the entries
#   next    the timestamp to poll from next (5s before the newest entry)
#   errors  entries grouped by what they say, newest group first
# Kept apart from the shell so scripts/test-logs can feed it a hand-written
# sample.

# A user id in a URL works as a credential, so it never gets printed
def scrub: gsub("(?<k>[?&]user=)[^&\\s\"]+"; "\(.k)<hidden>");

def one_line: gsub("\\s+"; " ");
def clip($n): if length > $n then .[:$n - 1] + "…" else . end;

def is_request: .httpRequest != null;

# "https://host/api/decision?user=x" -> "/api/decision": no host, no query
def path: (.httpRequest.requestUrl // "") | sub("^[a-z]+://[^/]*"; "") | sub("[?#].*$"; "") | if . == "" then "/" else . end;

# The path with ids taken out, so sessions don't each get a group: what
# follows the first segment under /api/ is :id, any other page is a session
def route:
  path
  | if . == "/" then .
    elif startswith("/api/") then
      (ltrimstr("/api/") | split("/")) as $s
      | "/api/" + $s[0] + (if ($s | length) > 1 then "/:id" else "" end)
    else "/:session" end;

def latency:
  (.httpRequest.latency // "" | rtrimstr("s") | tonumber? // null)
  | if . == null then "" else " " + (if . < 1 then "\(. * 1000 | round)ms" else "\(. * 10 | round / 10)s" end) end;

def seconds: sub("\\.[0-9]+Z$"; "Z") | fromdate;
def local($fmt): .timestamp | seconds | strflocaltime($fmt);

# The app's own text: jsonPayload.message, else the plain text line
def text: (.jsonPayload.message // .textPayload // "") | tostring | scrub | one_line;

# jsonPayload fields besides the message, as k=v (from #297: revision,
# frontend, kind, screen, request, status, browser)
def extras:
  (.jsonPayload // {})
  | del(.message, .severity, .time, .timestamp)
  | with_entries(select(.key | startswith("logging.googleapis.com/") | not))
  | to_entries
  | map("\(.key)=\(.value | if type == "string" then . else tojson end | scrub | one_line | clip(60))")
  | join(" ");

def sev: (.severity // "DEFAULT");

def line:
  "\(local("%H:%M:%S")) \(sev | .[:7] | . + (" " * (7 - length))) "
  + (if is_request
     then "\(.httpRequest.status // "-") \(.httpRequest.requestMethod // "-") \(path)\(latency)"
     else text + (extras | if . == "" then "" else "  " + . end)
     end);

# What an error entry is counted under
def key: if is_request then "\(.httpRequest.status // "-") \(.httpRequest.requestMethod // "-") \(route)" else text end;

def distinct_values($f): [.[] | .jsonPayload[$f]? // empty | tostring] | unique;

def group_errors:
  map(select((sev | IN("WARNING", "ERROR", "CRITICAL", "ALERT", "EMERGENCY")) or (sev == "DEFAULT" and (.logName // "" | endswith("stderr")))))
  | sort_by(.timestamp) | reverse
  | group_by(key)
  | map({key: (.[0] | key), count: length, newest: .[0], all: .})
  | sort_by(.newest.timestamp) | reverse
  | .[]
  | . as $g
  | ($g.all | [(distinct_values("revision") | select(length > 0) | "revision=" + join(",")),
                (distinct_values("frontend") | select(length > 0) | "frontend=" + join(","))] | join(" ")) as $v
  | "\($g.count | tostring | (" " * (5 - length)) + .)  \($g.newest | local("%m-%d %H:%M"))  \($g.newest | sev | .[:7] | . + (" " * (7 - length)))  \($g.key | clip(200))"
    + (if $v == "" then "" else "  [" + $v + "]" end);

if $mode == "lines" then .[] | line
elif $mode == "ids" then .[].insertId
elif $mode == "next" then (map(.timestamp) | max) as $t | if $t == null then empty else ($t | seconds - 5 | todate) end
elif $mode == "errors" then group_errors
else error("unknown mode") end
