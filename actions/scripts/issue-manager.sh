#!/bin/sh
# ----------------------------------------------------------------------------
# Licensed to the Apache Software Foundation (ASF) under one
# or more contributor license agreements.  See the NOTICE file
# distributed with this work for additional information
# regarding copyright ownership.  The ASF licenses this file
# to you under the Apache License, Version 2.0 (the
# "License"); you may not use this file except in compliance
# with the License.  You may obtain a copy of the License at
#
#    http://www.apache.org/licenses/LICENSE-2.0
#
# Unless required by applicable law or agreed to in writing,
# software distributed under the License is distributed on an
# "AS IS" BASIS, WITHOUT WARRANTIES OR CONDITIONS OF ANY
# KIND, either express or implied.  See the License for the
# specific language governing permissions and limitations
# under the License.

# Minimal issue manager script to handle a subset of prow-style commands
# Reads the GitHub issue_comment event JSON pointed to by GITHUB_EVENT_PATH
# Requires GITHUB_TOKEN env and GITHUB_REPOSITORY env (owner/repo)
# Pull request commands are handled by the dedicated pull request command workflow.
#
# Supported Commands:
# -------------------
# Command         | Function                    | Example                      | Status
# --------------- | --------------------------- | ---------------------------- | ------
# /assign         | Assign issue to users       | /assign or /assign @user     | Normal
# /unassign       | Unassign users              | /unassign or /unassign @user | Normal
# /lgtm           | Add lgtm label              | /lgtm                        | Normal
# /unlgtm         | Remove lgtm label           | /unlgtm                      | Normal
# /approve        | Add approved label          | /approve                     | Normal
# /area           | Add area label              | /area plugin                 | Normal
# /priority       | Add priority label          | /priority high               | Normal
# /remove         | Remove label                | /remove bug                  | Normal
# /hold           | Add hold label              | /hold                        | Normal
# /unhold         | Remove hold label           | /unhold                      | Normal
# /close          | Close issue                 | /close                       | Normal
# /reopen         | Reopen issue                | /reopen                      | Normal
# /lock           | Lock issue                  | /lock                        | Normal
# /unlock         | Unlock issue                | /unlock                      | Normal
# /milestone      | Set milestone               | /milestone 5                 | Normal
# /cc             | Mention users (comment)     | /cc @user1 @user2            | Normal
# /uncc           | Unmention users (comment)   | /uncc @user1                 | Normal

set -euo pipefail

GITHUB_API=${GITHUB_API:-https://api.github.com}

if [ -z "${GITHUB_TOKEN:-}" ]; then
  echo "GITHUB_TOKEN is required" >&2
  exit 1
fi

if [ -z "${GITHUB_EVENT_PATH:-}" ] || [ ! -f "${GITHUB_EVENT_PATH}" ]; then
  echo "GITHUB_EVENT_PATH not set or file missing: ${GITHUB_EVENT_PATH}" >&2
  exit 1
fi

if [ -z "${GITHUB_REPOSITORY:-}" ]; then
  echo "GITHUB_REPOSITORY is required (owner/repo)" >&2
  exit 1
fi

read_event() {
  jq -r "$1" "${GITHUB_EVENT_PATH}"
}

COMMENT_BODY=$(read_event '.comment.body // ""')
ISSUE_NUMBER=$(read_event '.issue.number')
ISSUE_AUTHOR=$(read_event '.issue.user.login // ""')
COMMENT_USER=$(read_event '.comment.user.login // ""')
IS_PULL_REQUEST=$(read_event '.issue.pull_request != null')

OWNER=$(echo "${GITHUB_REPOSITORY}" | cut -d/ -f1)
REPO=$(echo "${GITHUB_REPOSITORY}" | cut -d/ -f2)

COMMENTER_CAN_TRIAGE=false
COMMENTER_CAN_WRITE=false
PERMISSION_CHECKED=false

auth_header() {
  echo "Authorization: token ${GITHUB_TOKEN}"
}

api() {
  local method=$1 path=$2 data=${3:-}
  if [ -n "${data}" ]; then
    curl -fsS -X "${method}" -H "$(auth_header)" -H "Accept: application/vnd.github+json" \
      -H "Content-Type: application/json" --data "${data}" "${GITHUB_API}${path}"
  else
    curl -fsS -X "${method}" -H "$(auth_header)" -H "Accept: application/vnd.github+json" "${GITHUB_API}${path}"
  fi
}

trim() {
  printf "%s" "$1" | sed -e 's/^[[:space:]]*//' -e 's/[[:space:]]*$//'
}

to_lower() {
  printf "%s" "$1" | tr '[:upper:]' '[:lower:]'
}

load_commenter_permission() {
  if [ "$PERMISSION_CHECKED" = true ]; then
    return 0
  fi
  PERMISSION_CHECKED=true
  COMMENTER_CAN_TRIAGE=false
  COMMENTER_CAN_WRITE=false
  if [ -z "${COMMENT_USER}" ]; then
    return 0
  fi
  local encoded_user response level
  encoded_user=$(printf "%s" "${COMMENT_USER}" | jq -s -R -r @uri)
  response=$(api GET "/repos/${OWNER}/${REPO}/collaborators/${encoded_user}/permission" 2>/dev/null || true)
  if [ -z "${response}" ]; then
    return 0
  fi
  # GitHub's legacy `permission` field maps triage -> read and maintain -> write.
  # Derive effective capability from `user.permissions` flags when present,
  # falling back to `role_name` / `permission` while remaining fail-closed.
  level=$(printf "%s" "${response}" | jq -r '
    if (type != "object") then "none"
    elif ((.user | type) == "object" and (.user.permissions | type) == "object") then
      if (.user.permissions.admin == true) or (.user.permissions.maintain == true) or (.user.permissions.push == true) then "write"
      elif (.user.permissions.triage == true) then "triage"
      else "none"
      end
    else
      ((if (.role_name | type) == "string" then .role_name
        elif ((.user | type) == "object" and (.user.role_name | type) == "string") then .user.role_name
        else "" end) | ascii_downcase) as $role |
      ((if (.permission | type) == "string" then .permission else "" end) | ascii_downcase) as $perm |
      if ($perm == "admin" or $perm == "write" or $role == "admin" or $role == "maintain" or $role == "write") then "write"
      elif ($role == "triage") then "triage"
      else "none"
      end
    end
  ' 2>/dev/null || echo "none")
  case "$level" in
    write)
      COMMENTER_CAN_WRITE=true
      COMMENTER_CAN_TRIAGE=true
      ;;
    triage)
      COMMENTER_CAN_TRIAGE=true
      ;;
  esac
}

has_triage_permission() {
  load_commenter_permission
  [ "${COMMENTER_CAN_TRIAGE}" = true ]
}

has_write_permission() {
  load_commenter_permission
  [ "${COMMENTER_CAN_WRITE}" = true ]
}

is_issue_author() {
  if [ -z "${ISSUE_AUTHOR}" ] || [ -z "${COMMENT_USER}" ]; then
    return 1
  fi
  [ "$(to_lower "${ISSUE_AUTHOR}")" = "$(to_lower "${COMMENT_USER}")" ]
}

is_protected_label() {
  local lower
  lower=$(to_lower "$(trim "$1")")
  if [[ "$lower" =~ ^(status|issuespec|policy)[[:space:]]*: ]] \
    || [[ "$lower" == issue-spec/* ]] \
    || [[ "$lower" == triage/* ]] \
    || [[ "$lower" == "needs-issue" ]] \
    || [[ "$lower" == "issue:exempt" ]]; then
    return 0
  fi
  return 1
}

validate_usernames() {
  local u
  for u in "$@"; do
    if [[ ! "$u" =~ ^@?[a-zA-Z0-9-]+$ ]]; then
      return 1
    fi
  done
  return 0
}

users_json_from_bash_array() {
  # read users from args and output compact JSON array like ["user1","user2"]
  if [ $# -eq 0 ]; then
    echo '[]'
    return
  fi
  printf "%s\n" "$@" | sed 's/^@//' | jq -R -s -c 'split("\n") | map(select(length>0))'
}

add_label() {
  local label=$1
  if is_protected_label "$label"; then
    echo "Refusing to add protected governance label: $label" >&2
    return 0
  fi
  api POST "/repos/${OWNER}/${REPO}/issues/${ISSUE_NUMBER}/labels" "$(jq -nc --arg l "$label" '{labels:[$l]}')" >/dev/null || true
}

remove_label() {
  local label=$1
  if is_protected_label "$label"; then
    echo "Refusing to remove protected governance label: $label" >&2
    return 0
  fi
  encoded=$(printf "%s" "$label" | jq -s -R -r @uri)
  api DELETE "/repos/${OWNER}/${REPO}/issues/${ISSUE_NUMBER}/labels/${encoded}" >/dev/null || true
}

assign() {
  local users_json
  users_json=$(users_json_from_bash_array "$@")
  api POST "/repos/${OWNER}/${REPO}/issues/${ISSUE_NUMBER}/assignees" "$(jq -nc --argjson a "$users_json" '{assignees:$a}')" >/dev/null || true
}

unassign() {
  local users_json
  users_json=$(users_json_from_bash_array "$@")
  api DELETE "/repos/${OWNER}/${REPO}/issues/${ISSUE_NUMBER}/assignees" "$(jq -nc --argjson a "$users_json" '{assignees:$a}')" >/dev/null || true
}

close_issue() {
  api PATCH "/repos/${OWNER}/${REPO}/issues/${ISSUE_NUMBER}" '{"state":"closed"}' >/dev/null || true
}

reopen_issue() {
  api PATCH "/repos/${OWNER}/${REPO}/issues/${ISSUE_NUMBER}" '{"state":"open"}' >/dev/null || true
}

lock_issue() {
  api PUT "/repos/${OWNER}/${REPO}/issues/${ISSUE_NUMBER}/lock" '{"lock_reason":"resolved"}' >/dev/null || true
}

unlock_issue() {
  api DELETE "/repos/${OWNER}/${REPO}/issues/${ISSUE_NUMBER}/lock" >/dev/null || true
}

set_milestone() {
  local ms=$1
  if [ -z "$ms" ]; then
    echo "No milestone number provided to /milestone" >&2
    return
  fi
  api PATCH "/repos/${OWNER}/${REPO}/issues/${ISSUE_NUMBER}" "$(jq -nc --arg m "$ms" '{milestone:($m|tonumber)}')" >/dev/null || true
}

comment() {
  local body=$1
  api POST "/repos/${OWNER}/${REPO}/issues/${ISSUE_NUMBER}/comments" "$(jq -nc --arg b "$body" '{body:$b}')" >/dev/null || true
}

normalize_user() {
  local u=$1
  echo "${u#@}"
}

all_targets_are_commenter() {
  local commenter_lower target
  commenter_lower=$(to_lower "${COMMENT_USER}")
  if [ -z "${commenter_lower}" ]; then
    return 1
  fi
  for target in "$@"; do
    if [ "$(to_lower "$target")" != "${commenter_lower}" ]; then
      return 1
    fi
  done
  return 0
}

process_command() {
  local line
  line="$(trim "$1")"
  # Do not replay PR commands owned by the dedicated created-comment workflows.
  if [ "$IS_PULL_REQUEST" = true ]; then
    case "$line" in
      \/assign|\/assign[[:space:]]*|\/unassign|\/unassign[[:space:]]*|\/close|\/reopen|\/lgtm|\/unlgtm|\/cc|\/cc[[:space:]]*|\/uncc|\/uncc[[:space:]]*|\/hold|\/unhold|\/retest|\/classify|\/classify[[:space:]]*)
        return
        ;;
    esac
  fi
  case "$line" in
    \/accept|\/accept[[:space:]]*|\/unaccept|\/unaccept[[:space:]]*|\/confirm|\/confirm[[:space:]]*|\/unconfirm|\/unconfirm[[:space:]]*|\/classify|\/classify[[:space:]]*|\/triage|\/triage[[:space:]]*)
      return
      ;;
    \/assign|\/assign[[:space:]]*)
      args="$(trim "${line#\/assign}")"
      if [ -z "$args" ]; then
        if [ -n "$COMMENT_USER" ]; then
          assign "$COMMENT_USER"
        fi
      else
        read -ra users <<<"$args"
        if ! validate_usernames "${users[@]}"; then
          echo "Error: /assign requires valid GitHub usernames" >&2
          return
        fi
        for i in "${!users[@]}"; do
          users[$i]=$(normalize_user "${users[$i]}")
        done
        if all_targets_are_commenter "${users[@]}" || has_triage_permission; then
          assign "${users[@]}"
        else
          echo "Unauthorized /assign for other users by ${COMMENT_USER}; ignoring." >&2
        fi
      fi
      ;;
    \/unassign|\/unassign[[:space:]]*)
      args="$(trim "${line#\/unassign}")"
      if [ -z "$args" ]; then
        if [ -n "$COMMENT_USER" ]; then
          unassign "$COMMENT_USER"
        fi
      else
        read -ra users <<<"$args"
        if ! validate_usernames "${users[@]}"; then
          echo "Error: /unassign requires valid GitHub usernames" >&2
          return
        fi
        for i in "${!users[@]}"; do
          users[$i]=$(normalize_user "${users[$i]}")
        done
        if all_targets_are_commenter "${users[@]}" || has_triage_permission; then
          unassign "${users[@]}"
        else
          echo "Unauthorized /unassign for other users by ${COMMENT_USER}; ignoring." >&2
        fi
      fi
      ;;
    \/lgtm)
      if has_triage_permission; then
        add_label "lgtm"
      else
        echo "Unauthorized /lgtm by ${COMMENT_USER}; ignoring." >&2
      fi
      ;;
    \/unlgtm)
      if has_triage_permission; then
        remove_label "lgtm"
      else
        echo "Unauthorized /unlgtm by ${COMMENT_USER}; ignoring." >&2
      fi
      ;;
    \/approve)
      if has_write_permission; then
        add_label "approved"
      else
        echo "Unauthorized /approve by ${COMMENT_USER}; ignoring." >&2
      fi
      ;;
    \/area|\/area[[:space:]]*)
      lbl="$(trim "${line#\/area}")"
      if [ -z "$lbl" ]; then
        echo "Error: /area requires an area name (e.g., /area plugin)" >&2
      elif has_triage_permission; then
        add_label "area/$lbl"
      else
        echo "Unauthorized /area by ${COMMENT_USER}; ignoring." >&2
      fi
      ;;
    \/priority|\/priority[[:space:]]*)
      lbl="$(trim "${line#\/priority}")"
      if [ -z "$lbl" ]; then
        echo "Error: /priority requires a priority level (e.g., /priority high)" >&2
      elif has_triage_permission; then
        add_label "priority/$lbl"
      else
        echo "Unauthorized /priority by ${COMMENT_USER}; ignoring." >&2
      fi
      ;;
    \/remove|\/remove[[:space:]]*)
      lbl="$(trim "${line#\/remove}")"
      if [ -z "$lbl" ]; then
        echo "Error: /remove requires a label name (e.g., /remove bug)" >&2
      elif is_protected_label "$lbl"; then
        echo "Refusing to remove protected governance label: $lbl" >&2
      elif has_triage_permission; then
        remove_label "$lbl"
      else
        echo "Unauthorized /remove by ${COMMENT_USER}; ignoring." >&2
      fi
      ;;
    \/close)
      if is_issue_author || has_triage_permission; then
        close_issue
      else
        echo "Unauthorized /close by ${COMMENT_USER}; ignoring." >&2
      fi
      ;;
    \/reopen)
      if is_issue_author || has_triage_permission; then
        reopen_issue
      else
        echo "Unauthorized /reopen by ${COMMENT_USER}; ignoring." >&2
      fi
      ;;
    \/lock)
      if has_write_permission; then
        lock_issue
      else
        echo "Unauthorized /lock by ${COMMENT_USER}; ignoring." >&2
      fi
      ;;
    \/unlock)
      if has_write_permission; then
        unlock_issue
      else
        echo "Unauthorized /unlock by ${COMMENT_USER}; ignoring." >&2
      fi
      ;;
    \/milestone|\/milestone[[:space:]]*)
      ms="$(trim "${line#\/milestone}")"
      if [ -z "$ms" ] || [[ ! "$ms" =~ ^[0-9]+$ ]]; then
        echo "Error: /milestone requires a valid milestone number (e.g., /milestone 5)" >&2
      elif has_triage_permission; then
        set_milestone "$ms"
      else
        echo "Unauthorized /milestone by ${COMMENT_USER}; ignoring." >&2
      fi
      ;;
    \/hold)
      if has_triage_permission; then
        add_label "hold"
      else
        echo "Unauthorized /hold by ${COMMENT_USER}; ignoring." >&2
      fi
      ;;
    \/unhold)
      if has_triage_permission; then
        remove_label "hold"
      else
        echo "Unauthorized /unhold by ${COMMENT_USER}; ignoring." >&2
      fi
      ;;
    \/cc|\/cc[[:space:]]*)
      users_str="$(trim "${line#\/cc}")"
      if [ -z "$users_str" ]; then
        echo "Warning: /cc requires usernames (e.g., /cc @user1 @user2)" >&2
      else
        read -ra users <<<"$users_str"
        if validate_usernames "${users[@]}"; then
          comment "cc: $users_str"
        else
          echo "Error: /cc requires valid GitHub usernames" >&2
        fi
      fi
      ;;
    \/uncc|\/uncc[[:space:]]*)
      users_str="$(trim "${line#\/uncc}")"
      if [ -z "$users_str" ]; then
        echo "Warning: /uncc requires usernames (e.g., /uncc @user1 @user2)" >&2
      else
        read -ra users <<<"$users_str"
        if validate_usernames "${users[@]}"; then
          comment "uncc: $users_str"
        else
          echo "Error: /uncc requires valid GitHub usernames" >&2
        fi
      fi
      ;;
    *)
      echo "No recognized command: $line" >&2
      ;;
  esac
}

main() {
  local in_code_block=false line trimmed
  while IFS= read -r line || [ -n "$line" ]; do
    line="${line%$'\r'}"
    trimmed="$(trim "$line")"
    if [[ "$trimmed" =~ ^(\`\`\`|~~~) ]]; then
      if [ "$in_code_block" = true ]; then
        in_code_block=false
      else
        in_code_block=true
      fi
      continue
    fi
    if [ "$in_code_block" = true ]; then
      continue
    fi
    if [[ "$trimmed" =~ ^/ ]]; then
      echo "Processing command: $trimmed"
      process_command "$trimmed"
    fi
  done <<<"$COMMENT_BODY"
}

main
