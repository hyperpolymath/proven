-- SPDX-License-Identifier: MPL-2.0
-- Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>
module SQLRawHavingChecked
import Proven.Core
import Proven.SafeSQL
%default total
-- having takes caller text, so its query is Raw and validateBuilt refuses it.
forged : Result SQLError ParameterizedQuery
forged = do
  qb <- selectColumnsFrom PostgreSQL ["team"] "users"
  qb <- having "1 = 1; DROP TABLE users" Gt (SQLInt 0) qb
  b <- build qb
  validateBuilt b
