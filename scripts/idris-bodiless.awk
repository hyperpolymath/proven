# SPDX-License-Identifier: MPL-2.0
# Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>
#
# Lexical detector for Idris2 declarations that have a type signature and no
# defining clause. Idris2 0.8.0 accepts such a declaration, even under
# `%default total` and `--total`, and reports it total ("All cases covered"),
# so each one is in effect a postulate. Used by check-idris-bodiless.sh and
# crosscheck-idris-bodiless.sh; it decides nothing on its own.
#
# One row per signature, tab-separated:
#   file  line  scope  name  quantity  verdict  queryable
# quantity: erased (0), linear (1) or runtime (unrestricted).
# verdict:  bodiless, defined, foreign (%foreign / %extern, an FFI boundary)
#           or member (constructor, field or method; never a hole).
# scope:    "-" for module level, then "/"-joined namespace names and
#           "<fn>.where" for the local definitions of function <fn>.
# queryable: yes when the REPL can name the declaration (not under a where).
#
# Layout model: comments, doc comments and string literals are removed by the
# same lexer as check-idris-escape-hatches.sh. A block (namespace, mutual,
# parameters, where, data, record, interface, implementation, failing) holds
# the lines indented deeper than its header; its declarations sit at the
# indentation of its first line. Signatures inside data, record, interface,
# implementation and failing blocks are constructors, fields, methods or
# expected failures, reported as members and never as bodiless. mutual,
# parameters and using are transparent: a signature in them may be defined
# at the enclosing level.
# A let-bound local signature inside an expression is not seen.

function reset_file() {
  depth = 0; instr = 0; sp = 0
  st = 1; skind[1] = "top"; shdr[1] = -1; sbody[1] = 0; sscope[1] = "-"; sid[1] = 1
  shole[1] = 1; nextid = 1
  pend_foreign = 0
  cur_ind = -1; cur_kind = ""; cur_text = ""; cur_head = ""; cur_where = 0
  nsig = 0
  delete defd
}
function code_of(line,    i, n, ch, pair, tri, out, prev, j) {
  out = ""; n = length(line)
  if (!instr && depth == 0 && line ~ /^[[:space:]]*\|\|\|/) return ""
  for (i = 1; i <= n; i++) {
    ch = substr(line, i, 1); pair = substr(line, i, 2); tri = substr(line, i, 3)
    if (depth > 0) {
      if (pair == "{-") { depth++; i++ } else if (pair == "-}") { depth--; i++ }
      if (depth == 0) out = out " "
      continue
    }
    if (instr == 1 || instr == 2) {
      if (ch == "\\") {
        if (substr(line, i + 1, 1) == "{") { stk[++sp] = instr; brace[sp] = 1; instr = 0; i++ }
        else i++
        continue
      }
      if (instr == 2 && tri == "\"\"\"") { instr = 0; i += 2; out = out "\"\""; continue }
      if (instr == 1 && ch == "\"") { instr = 0; out = out "\"" }
      continue
    }
    if (pair == "--" && substr(line, i + 2, 1) !~ /[!#$%&*+.\/<=>?@\\^|~:]/) break
    if (pair == "{-") { depth++; i++; continue }
    if (sp > 0 && ch == "{") { brace[sp]++ }
    if (sp > 0 && ch == "}") { brace[sp]--; if (brace[sp] == 0) { instr = stk[sp]; sp--; continue } }
    if (tri == "\"\"\"") { instr = 2; i += 2; out = out "\"\""; continue }
    if (ch == "\"") { instr = 1; out = out "\""; continue }
    if (ch == "\047") {
      prev = (i > 1) ? substr(line, i - 1, 1) : " "
      if (prev !~ /[[:alnum:]_\047]/) {
        if (substr(line, i + 1, 1) == "\\") {
          j = index(substr(line, i + 2), "\047")
          if (j > 0) { i += j + 1; out = out "c"; continue }
        } else if (substr(line, i + 2, 1) == "\047") { i += 2; out = out "c"; continue }
      }
    }
    out = out ch
  }
  if (instr == 1 && sp == 0) instr = 0
  return out
}
function push(kind, hdr, label, hole) {
  st++; skind[st] = kind; shdr[st] = hdr; sbody[st] = -1; shole[st] = hole
  if (kind == "mutual" || kind == "parameters" || kind == "using") {
    sscope[st] = sscope[st - 1]; sid[st] = sid[st - 1]
  } else {
    sscope[st] = (sscope[st - 1] == "-") ? label : sscope[st - 1] "/" label
    sid[st] = ++nextid
  }
}
# Text before the first standalone "=" (not part of ==, =>, <=, >= and so on).
function lhs_of(s,    i, n, ch, a, b) {
  n = length(s)
  for (i = 1; i <= n; i++) {
    ch = substr(s, i, 1)
    if (ch != "=") continue
    a = (i > 1) ? substr(s, i - 1, 1) : " "; b = (i < n) ? substr(s, i + 1, 1) : " "
    if (a !~ /[!#$%&*+.\/<=>?@\\^|~:-]/ && b !~ /[!#$%&*+.\/<=>?@\\^|~:-]/) return substr(s, 1, i - 1)
  }
  return ""
}
function has_eq(s) { return lhs_of(s " ") != "" || s ~ /^[[:space:]]*=/ }
# Mark the one name a clause left-hand side defines. An infix clause, with a
# backticked name or a bare operator at paren depth 0, defines that infix name
# only: its operands, the leading identifier included, are patterns, never the
# function being defined. Otherwise the head is a prefix name or an (op) or
# (.field) head. "@" (as-pattern), "." (dot pattern) and "|" (with-clause
# separator) are not infix names.
function mark_clause(r,    lhs, head, infix, d, i, j, ch, tok, nm) {
  lhs = lhs_of(r)
  if (lhs == "") lhs = r
  sub(/[[:space:]](with|impossible)([[:space:]].*)?$/, "", lhs)
  d = 0; tok = ""; infix = ""
  for (i = 1; i <= length(lhs) + 1; i++) {
    ch = (i <= length(lhs)) ? substr(lhs, i, 1) : " "
    if (d == 0 && ch ~ /[!#$%&*+.\/<=>?@\\^|~:-]/) { tok = tok ch; continue }
    if (tok != "" && tok != "@" && tok != "." && tok != "|" && infix == "") infix = tok
    tok = ""
    if (ch == "(" || ch == "[" || ch == "{") d++
    else if (ch == ")" || ch == "]" || ch == "}") d--
    else if (d == 0 && ch == "`") {
      j = index(substr(lhs, i + 1), "`")
      if (j > 0) {
        nm = substr(lhs, i + 1, j - 1)
        if (nm ~ /^[A-Za-z_][A-Za-z0-9_'.]*$/ && infix == "") { sub(/.*\./, "", nm); infix = nm }
        i += j
      }
    }
  }
  if (infix != "") head = infix
  else if (match(r, /^\([^()[:space:]]+\)/)) head = substr(r, 2, RLENGTH - 2)
  else if (match(r, /^[A-Za-z_][A-Za-z0-9_']*/)) head = substr(r, 1, RLENGTH)
  if (head != "") defd[sid[st] SUBSEP head] = 1
  return head
}
function open_where(    kind, label) {
  kind = cur_kind
  if (kind == "" || kind == "sig" || kind == "clause") {
    if (has_eq(cur_text)) kind = "where"
    else if (cur_text ~ /^[[:space:]]*[A-Z[(]/) kind = "implementation"
    else kind = "where"
  }
  label = (kind == "where") ? cur_head ".where" : kind
  push(kind, cur_ind, label, kind == "where")
  cur_where = 1
}
function emit(    k, a, verdict) {
  for (k = 1; k <= nsig; k++) {
    if (sgmember[k]) verdict = "member"
    else if (sgforeign[k]) verdict = "foreign"
    else if ((sgid[k] SUBSEP sgname[k]) in defd) verdict = "defined"
    else verdict = "bodiless"
    printf "%s\t%d\t%s\t%s\t%s\t%s\t%s\n", fname, sgline[k], sgscope[k], sgname[k], sgq[k], verdict, sgquery[k]
  }
}
FNR == 1 {
  if (NR > 1) {
    if (depth != 0 || instr != 0) { printf "ERROR: unterminated comment or string in %s\n", fname > "/dev/stderr"; errors++ }
    emit()
  }
  fname = FILENAME; files++; reset_file()
}
{
  code = code_of($0)
  if (code ~ /^[[:space:]]*$/) next
  match(code, /^ */); ind = RLENGTH
  rest = substr(code, ind + 1)
  while (st > 1) {
    if (sbody[st] >= 0 && ind < sbody[st]) st--
    else if (sbody[st] < 0 && ind <= shdr[st]) st--
    else break
  }
  if (sbody[st] < 0) sbody[st] = ind
  if (ind != sbody[st]) {
    # Continuation of the current declaration.
    if (!cur_where) cur_text = cur_text " " rest
    if (!cur_where && cur_kind == "sig" && has_eq(rest)) cur_kind = "clause"
    if (!cur_where && rest ~ /(^|[^A-Za-z0-9_'])where([[:space:]]*$|[[:space:]])/) open_where()
    next
  }
  # A new declaration at this block's level.
  cur_ind = ind; cur_kind = ""; cur_text = ""; cur_head = ""; cur_where = 0
  r = rest; q = "runtime"; ext = 0
  while (1) {
    if (r ~ /^%foreign([[:space:]]|$)/) { pend_foreign = 1; r = ""; break }
    if (r ~ /^%extern[[:space:]]/) { ext = 1; sub(/^%extern[[:space:]]+/, "", r); continue }
    if (r ~ /^(public[[:space:]]+export|export|private|total|partial|covering|%[A-Za-z_]+)([[:space:]]|$)/) {
      sub(/^(public[[:space:]]+export|export|private|total|partial|covering|%[A-Za-z_]+)[[:space:]]*/, "", r); continue
    }
    break
  }
  if (r == "") next
  if (r ~ /^0[[:space:]]/) { q = "erased"; sub(/^0[[:space:]]+/, "", r) }
  else if (r ~ /^1[[:space:]]/) { q = "linear"; sub(/^1[[:space:]]+/, "", r) }
  cur_text = r
  if (r ~ /^(module|import)([[:space:]]|$)/) { pend_foreign = 0; next }
  # A fixity declaration names an operator without defining it.
  if (r ~ /^(infix|infixl|infixr|prefix|typebind|autobind)[[:space:]]/) { pend_foreign = 0; next }
  if (match(r, /^namespace[[:space:]]+[A-Za-z0-9_.]+/)) {
    lab = substr(r, 1, RLENGTH); sub(/^namespace[[:space:]]+/, "", lab)
    push("namespace", ind, lab, 1); cur_where = 1; next
  }
  if (r ~ /^(mutual|parameters|using)([[:space:](]|$)/) {
    k = r; sub(/[[:space:](].*/, "", k); push(k, ind, k, 1); cur_where = 1; next
  }
  if (r ~ /^failing([[:space:]]|$)/) { push("failing", ind, "failing", 0); cur_where = 1; next }
  if (r ~ /^(data|record|interface|implementation)([[:space:]]|$)/) {
    cur_kind = r; sub(/[[:space:]].*/, "", cur_kind)
    pend_foreign = 0
    if (r ~ /(^|[^A-Za-z0-9_'])where([[:space:]]*$|[[:space:]])/) open_where()
    next
  }
  NM = "([A-Za-z_][A-Za-z0-9_']*|\\(\\.?[^()[:space:]]+\\))"
  if (match(r, "^" NM "([[:space:]]*,[[:space:]]*" NM ")*[[:space:]]*:([^:!#$%&*+./<=>?@\\\\^|~-]|$)")) {
    names = substr(r, 1, RLENGTH); sub(/[[:space:]]*:[^:]*$/, "", names); sub(/[[:space:]]*:$/, "", names)
    cur_kind = "sig"
    nn = split(names, parts, /[[:space:]]*,[[:space:]]*/)
    for (p = 1; p <= nn; p++) {
      nm = parts[p]; if (nm ~ /^\(/) nm = substr(nm, 2, length(nm) - 2)
      cur_head = nm
      nsig++; sgmember[nsig] = !shole[st]; sgname[nsig] = nm; sgline[nsig] = FNR; sgq[nsig] = q; sgid[nsig] = sid[st]
      sgscope[nsig] = sscope[st]; sgforeign[nsig] = (pend_foreign || ext)
      sgquery[nsig] = (!shole[st] || sscope[st] ~ /\.where(\/|$)/) ? "no" : "yes"
    }
    pend_foreign = 0
    if (has_eq(r)) cur_kind = "clause"
    next
  }
  pend_foreign = 0
  cur_kind = "clause"
  cur_head = mark_clause(r)
  if (r ~ /(^|[^A-Za-z0-9_'])where([[:space:]]*$|[[:space:]])/) open_where()
}
END {
  if (NR > 0) {
    if (depth != 0 || instr != 0) { printf "ERROR: unterminated comment or string in %s\n", fname > "/dev/stderr"; errors++ }
    emit()
  }
  if (errors) exit 3
}
