{
  writers,
  lib,
  gnused,
  curl,
  jq,
}:
let
  model = "gemini-2.5-flash-lite";
in
writers.writeBashBin "radio-news" ''
  set -efu
  PATH=$PATH:${
    lib.makeBinPath [
      gnused
      curl
      jq
    ]
  }

  # stdout carries gemini's answer, so the log goes to stderr
  log() { echo "$@" >&2; }

  log "fetching the hacker news front page"
  # algolia's front_page tag mirrors news.ycombinator.com, with points and comments
  EVENTS=$(
    curl -sS --fail 'https://hn.algolia.com/api/v1/search?tags=front_page&hitsPerPage=30' \
      | jq '
        .hits
        | map(select(.points != null))
        | sort_by(-.points)
        | .[:15]
        | map({
            title,
            site: (.url // "" | sub("^https?://(www\\.)?"; "") | sub("/.*"; "")),
            points,
            comments: .num_comments,
            text: (.story_text // "" | gsub("<[^>]*>"; " ") | .[:500])
          }
          | if .text == "" then del(.text) end)
      '
  )
  log "$(jq length <<< "$EVENTS") stories:"
  jq -r '.[] | "- \(.title) (\(.points) points)"' <<< "$EVENTS" >&2

  SYSTEM_PROMPT=$(cat <<EOF
  You write the tech news segment of a radio broadcast. It is read aloud by a
  text-to-speech voice, so write plain spoken prose: no markdown, lists, URLs,
  emoji or parentheses. Say numbers and abbreviations the way a person would
  read them out.

  The input is the current Hacker News front page, highest-voted first, as JSON
  with each story's headline, source site, votes, comment count and sometimes
  its text.

  - Pick the three to five stories a curious listener would most want to hear,
    favouring vote and comment counts, and skip job ads and self-promotion.
  - Give each one or two sentences: what happened and why it matters.
  - State only what the input says. Do not invent figures, names or outcomes;
    if a headline is vague, say less rather than guess.
  - Do not mention Hacker News, votes, comments or the source websites.
  - Connect the stories with natural transitions, not "first", "second".
  - Stay under 120 words.

  Begin with: "Here's what's new in tech." End with a single short sign-off.
  EOF
  )

  REQUEST=$(cat <<EOF
  {
      "system_instruction": {
        "parts": [
          {
            "text": $(jq -Rs <<< "$SYSTEM_PROMPT")
          }
        ]
      },
      "contents": [
        {
          "parts": [
            {
              "text": $(jq -Rs <<< "$EVENTS")
            }
          ]
        }
      ]
    }
  EOF
  )

  log "asking ${model} for a digest"
  # the error body is the only clue to why gemini refused, so keep it in the journal
  RESPONSE=$(echo "$REQUEST" | curl "https://generativelanguage.googleapis.com/v1beta/models/${model}:generateContent" -sS --fail-with-body -H @<(printf 'x-goog-api-key: %s\n' "$GEMINI_API_KEY") -H "Content-Type: application/json" -d @-) || {
    log "$RESPONSE"
    exit 1
  }
  jq -r '"gemini finished (\(.candidates[0].finishReason), \(.usageMetadata.totalTokenCount) tokens)"' <<< "$RESPONSE" >&2
  echo "$RESPONSE"
''
