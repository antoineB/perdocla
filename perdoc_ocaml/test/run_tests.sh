#!/usr/bin/env bash
# Integration tests for the perdoc CLI: createdb, add (with tags), get, list,
# tags, suggest-tags, merge and delete.
# Does NOT exercise the "encrypt"/"decrypt" subcommands.
set -uo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
ROOT_DIR="$(cd "$SCRIPT_DIR/.." && pwd)"
BIN="$ROOT_DIR/_build/default/main.exe"

GUIDE_PDF="$SCRIPT_DIR/guide_pratique_facturation_electronique.pdf"
REMB_PDF="$SCRIPT_DIR/pas_a_pas_aide_carburant_travailleurs_grands_rouleurs.pdf"
TVA_PDF="$SCRIPT_DIR/remboursement_de_tva.pdf"

# document.filename only ever stores the basename (see common.ml's
# insert_document), so --filename lookups must match on that, not the full
# path used with `add`.
GUIDE_NAME="$(basename "$GUIDE_PDF")"
REMB_NAME="$(basename "$REMB_PDF")"
TVA_NAME="$(basename "$TVA_PDF")"

WORKDIR="$(mktemp -d)"
DB="$WORKDIR/test.db"
KEY="$WORKDIR/test.key"
trap 'rm -rf "$WORKDIR"' EXIT

# Every command below passes --db explicitly, which now also remembers the
# path in the XDG config; redirect that to the workdir so running the tests
# never touches the real user's ~/.config/perdoc/config.json.
export XDG_CONFIG_HOME="$WORKDIR/config"

pass=0
fail=0

ok() { pass=$((pass + 1)); echo "  OK   - $1"; }
ko() { fail=$((fail + 1)); echo "  FAIL - $1"; }

assert_contains() {
  local desc="$1" haystack="$2" needle="$3"
  if [[ "$haystack" == *"$needle"* ]]; then
    ok "$desc"
  else
    ko "$desc (expected to contain \"$needle\", got: $haystack)"
  fi
}

assert_line_count() {
  local desc="$1" haystack="$2" expected="$3"
  local count=0
  [[ -n "$haystack" ]] && count=$(printf '%s\n' "$haystack" | grep -c .)
  if [[ "$count" -eq "$expected" ]]; then
    ok "$desc"
  else
    ko "$desc (expected $expected line(s), got $count: $haystack)"
  fi
}

assert_equal() {
  local desc="$1" actual="$2" expected="$3"
  if [[ "$actual" == "$expected" ]]; then
    ok "$desc"
  else
    ko "$desc (expected \"$expected\", got \"$actual\")"
  fi
}

echo "== build =="
(cd "$ROOT_DIR" && dune build) || { echo "build failed"; exit 1; }

echo "== setup =="
"$BIN" createdb --db "$DB" >/dev/null 2>&1
[[ -f "$DB" ]] && ok "createdb creates the database file" || ko "createdb creates the database file"

# --key holds the human-typed master passphrase (stretched into the actual
# AES key via Common.master_key_of_passphrase), not a raw key - see cli.ml.
printf 'correct horse battery staple' > "$KEY"

echo "== add =="
out=$("$BIN" add "$GUIDE_PDF" --tags guide --key "$KEY" --db "$DB" --no-index 2>&1)
assert_contains "add guide pdf tagged 'guide'" "$out" "Inserted document $GUIDE_PDF"

out=$("$BIN" add "$REMB_PDF" --tags guide,remboursement --key "$KEY" --db "$DB" --no-index 2>&1)
assert_contains "add remboursement pdf tagged 'guide,remboursement'" "$out" "Inserted document $REMB_PDF"

out=$("$BIN" add "$TVA_PDF" --tags guide,remboursement --key "$KEY" --db "$DB" --no-index 2>&1)
assert_contains "add tva pdf tagged 'guide,remboursement'" "$out" "Inserted document $TVA_PDF"

guide_id=$("$BIN" list --filename "$GUIDE_NAME" --db "$DB" 2>&1 | cut -d: -f1)
remb_id=$("$BIN" list --filename "$REMB_NAME" --db "$DB" 2>&1 | cut -d: -f1)
tva_id=$("$BIN" list --filename "$TVA_NAME" --db "$DB" 2>&1 | cut -d: -f1)

echo "== list =="
out=$("$BIN" list --db "$DB" 2>&1)
assert_line_count "list with no filter returns all three documents" "$out" 3
assert_contains "list shows the guide pdf" "$out" "guide_pratique_facturation_electronique.pdf"
assert_contains "list shows the carburant pdf" "$out" "pas_a_pas_aide_carburant_travailleurs_grands_rouleurs.pdf"
assert_contains "list shows the tva pdf" "$out" "remboursement_de_tva.pdf"

out=$("$BIN" list --filename "$GUIDE_NAME" --db "$DB" 2>&1)
assert_line_count "list --filename matches exactly one document" "$out" 1

out=$("$BIN" list --tags guide --key "$KEY" --db "$DB" 2>&1)
assert_line_count "list --tags guide returns all three documents" "$out" 3

out=$("$BIN" list --tags remboursement --key "$KEY" --db "$DB" 2>&1)
assert_line_count "list --tags remboursement returns two documents" "$out" 2
assert_contains "list --tags remboursement returns the carburant pdf" "$out" "pas_a_pas_aide_carburant_travailleurs_grands_rouleurs.pdf"
assert_contains "list --tags remboursement returns the tva pdf" "$out" "remboursement_de_tva.pdf"

out=$("$BIN" list --tags guide,remboursement --key "$KEY" --db "$DB" 2>&1)
assert_line_count "list --tags guide,remboursement (AND) returns two documents" "$out" 2
assert_contains "list --tags guide,remboursement returns the carburant pdf" "$out" "pas_a_pas_aide_carburant_travailleurs_grands_rouleurs.pdf"
assert_contains "list --tags guide,remboursement returns the tva pdf" "$out" "remboursement_de_tva.pdf"

out=$("$BIN" list --tags nope --key "$KEY" --db "$DB" 2>&1)
assert_line_count "list --tags nope returns no document" "$out" 0

echo "== tags =="
out=$("$BIN" tags --key "$KEY" --db "$DB" 2>&1)
assert_line_count "tags lists the two distinct tags" "$out" 2
assert_contains "tags shows 'guide' used by three documents" "$out" "guide (3)"
assert_contains "tags shows 'remboursement' used by two documents" "$out" "remboursement (2)"

echo "== get =="
out=$("$BIN" get "$guide_id" --key "$KEY" --db "$DB" 2>&1)
assert_contains "get returns the guide document" "$out" "guide_pratique_facturation_electronique.pdf"

out=$("$BIN" get 999999 --key "$KEY" --db "$DB" 2>&1)
assert_contains "get with an unknown id reports not found" "$out" "No document with this id"

"$BIN" get "$guide_id" --tags urgent --key "$KEY" --db "$DB" >/dev/null 2>&1
out=$("$BIN" list --tags urgent --key "$KEY" --db "$DB" 2>&1)
assert_line_count "get --tags adds a new tag, visible via list --tags" "$out" 1
assert_contains "the newly tagged document is the guide pdf" "$out" "guide_pratique_facturation_electronique.pdf"

tag_count_before=$(sqlite3 "$DB" "SELECT COUNT(*) FROM tag;")
"$BIN" get "$guide_id" --tags urgent --key "$KEY" --db "$DB" >/dev/null 2>&1
tag_count_after=$(sqlite3 "$DB" "SELECT COUNT(*) FROM tag;")
assert_equal "re-adding an existing tag does not create a duplicate" "$tag_count_after" "$tag_count_before"

"$BIN" get "$remb_id" --date 2024-03-21 --key "$KEY" --db "$DB" >/dev/null 2>&1
stored_date=$(sqlite3 "$DB" "SELECT user_date FROM document WHERE id = $remb_id;")
assert_equal "get --date updates the document's date" "$stored_date" "2024-03-21"

echo "== merge =="
page_count_guide_before=$(sqlite3 "$DB" "SELECT COUNT(*) FROM page WHERE document_id = $guide_id;")
assert_equal "guide document has one page before merge" "$page_count_guide_before" "1"

index_count_guide_before=$(sqlite3 "$DB" "SELECT COUNT(*) FROM document_inverted_index WHERE document_id = $guide_id;")
assert_equal "guide document has no index entries before merge (added with --no-index)" "$index_count_guide_before" "0"

out=$("$BIN" merge "$guide_id" "$remb_id" --key "$KEY" --db "$DB" 2>&1)
assert_contains "merge reports the merged document ids" "$out" "Merged document(s) $remb_id into document $guide_id"

out=$("$BIN" list --db "$DB" 2>&1)
assert_line_count "list shows one fewer document after merge" "$out" 2
if [[ "$out" == *"pas_a_pas_aide_carburant_travailleurs_grands_rouleurs.pdf"* ]]; then
  ko "merged-away remboursement pdf no longer appears in list"
else
  ok "merged-away remboursement pdf no longer appears in list"
fi

page_count_guide_after=$(sqlite3 "$DB" "SELECT COUNT(*) FROM page WHERE document_id = $guide_id;")
assert_equal "guide document has both pages after merge" "$page_count_guide_after" "2"

page_orders=$(sqlite3 "$DB" "SELECT \"order\" FROM page WHERE document_id = $guide_id ORDER BY \"order\";")
assert_equal "merged pages are renumbered 1 and 2" "$page_orders" "$(printf '1\n2')"

index_count_guide_after=$(sqlite3 "$DB" "SELECT COUNT(*) FROM document_inverted_index WHERE document_id = $guide_id;")
if [[ "$index_count_guide_after" -gt 0 ]]; then
  ok "merge rebuilds the target document's inverted index"
else
  ko "merge rebuilds the target document's inverted index (expected more than 0 entries, got $index_count_guide_after)"
fi

out=$("$BIN" list --tags urgent --key "$KEY" --db "$DB" 2>&1)
assert_line_count "the target document keeps its own tags after merge" "$out" 1

out=$("$BIN" get "$remb_id" --key "$KEY" --db "$DB" 2>&1)
assert_contains "the merged-away source document is deleted" "$out" "No document with this id"

tag_document_count_remb_after=$(sqlite3 "$DB" "SELECT COUNT(*) FROM tag_document WHERE document_id = $remb_id;")
assert_equal "merge removes the source document's tag associations" "$tag_document_count_remb_after" "0"

out=$("$BIN" merge 999999 "$guide_id" --key "$KEY" --db "$DB" 2>&1)
assert_contains "merge with an unknown target id reports an error" "$out" "No document with id 999999"

out=$("$BIN" merge "$guide_id" 999999 --key "$KEY" --db "$DB" 2>&1)
assert_contains "merge with an unknown source id reports an error" "$out" "No document with id 999999"

echo "== delete =="
page_count_before=$(sqlite3 "$DB" "SELECT COUNT(*) FROM page WHERE document_id = $tva_id;")
assert_equal "tva document has a page before deletion" "$page_count_before" "1"

out=$("$BIN" delete "$tva_id" --db "$DB" 2>&1)
assert_contains "delete reports the document was deleted" "$out" "Deleted document $tva_id"

out=$("$BIN" list --db "$DB" 2>&1)
assert_line_count "list no longer shows the deleted document" "$out" 1
if [[ "$out" == *"remboursement_de_tva.pdf"* ]]; then
  ko "deleted tva pdf no longer appears in list"
else
  ok "deleted tva pdf no longer appears in list"
fi

page_count_after=$(sqlite3 "$DB" "SELECT COUNT(*) FROM page WHERE document_id = $tva_id;")
assert_equal "delete removes the document's pages" "$page_count_after" "0"

tag_document_count_after=$(sqlite3 "$DB" "SELECT COUNT(*) FROM tag_document WHERE document_id = $tva_id;")
assert_equal "delete removes the document's tag associations" "$tag_document_count_after" "0"

out=$("$BIN" get "$tva_id" --key "$KEY" --db "$DB" 2>&1)
assert_contains "deleted document is no longer reachable via get" "$out" "No document with this id"

out=$("$BIN" delete 999999 --db "$DB" 2>&1)
assert_contains "delete with an unknown id reports not found" "$out" "No document with this id"

echo "== suggest-tags =="
out=$("$BIN" suggest-tags 999999 --key "$KEY" --db "$DB" 2>&1)
assert_contains "suggest-tags with an unknown id reports not found" "$out" "No document with this id"

# guide_id already carries tags "guide" and "urgent" (added earlier); a
# document is never a suggestion for a tag it already has, regardless of
# any text-similarity score, so those two must never appear in its own
# suggestions.
out=$("$BIN" suggest-tags "$guide_id" --key "$KEY" --db "$DB" --threshold 0 2>&1)
if [[ "$out" == *"guide ("* || "$out" == *"urgent ("* ]]; then
  ko "suggest-tags never re-suggests a tag already on the document (got: $out)"
else
  ok "suggest-tags never re-suggests a tag already on the document"
fi

out=$("$BIN" suggest-tags "$guide_id" --key "$KEY" --db "$DB" --threshold 1.1 2>&1)
assert_contains "suggest-tags with an unreachable threshold suggests nothing" "$out" "No tag suggestion for document $guide_id"

out=$("$BIN" suggest-tags "$guide_id" --key "$KEY" --db "$DB" --threshold 0 --limit 1 2>&1)
suggestion_lines=0
[[ -n "$out" ]] && suggestion_lines=$(printf '%s\n' "$out" | grep -c .)
if [[ "$suggestion_lines" -le 1 ]]; then
  ok "suggest-tags --limit 1 returns at most one suggestion"
else
  ko "suggest-tags --limit 1 returns at most one suggestion (got $suggestion_lines lines: $out)"
fi

# Add a second, indexed, differently-tagged document topically close to the
# guide pdf, then ask for suggestions on a fresh indexed/untagged document:
# exercises the real TF-IDF ranking path end-to-end without asserting on
# exact OCR'd vocabulary (which depends on the installed tesseract/mutool).
"$BIN" add "$REMB_PDF" --tags fiscal --key "$KEY" --db "$DB" >/dev/null 2>&1
out=$("$BIN" add "$TVA_PDF" --key "$KEY" --db "$DB" 2>&1)
assert_contains "add tva pdf again, indexed and untagged, for suggest-tags" "$out" "Inserted document $TVA_PDF"
tva2_id=$("$BIN" list --filename "$TVA_NAME" --db "$DB" 2>&1 | cut -d: -f1)

out=$("$BIN" suggest-tags "$tva2_id" --key "$KEY" --db "$DB" --threshold 0 2>&1)
if [[ "$out" == *"Fatal error"* || "$out" == *"Exception"* ]]; then
  ko "suggest-tags runs without crashing on a fresh indexed document (got: $out)"
else
  ok "suggest-tags runs without crashing on a fresh indexed document"
fi

echo
echo "== summary: $pass passed, $fail failed =="
[[ "$fail" -eq 0 ]] && exit 0 || exit 1
