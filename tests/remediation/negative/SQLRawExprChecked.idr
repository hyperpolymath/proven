-- SPDX-License-Identifier: MPL-2.0
-- Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>
module SQLRawExprChecked
import Proven.Core
import Proven.SafeSQL
%default total
-- selectExpr takes caller text, so its query is Raw.
forged : Result SQLError (Query Checked)
forged = do
  qb <- selectFrom PostgreSQL "users"
  build (selectExpr ["pg_sleep(10)"] qb)
