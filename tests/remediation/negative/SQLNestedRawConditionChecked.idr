-- SPDX-License-Identifier: MPL-2.0
-- Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>
module SQLNestedRawConditionChecked
import Proven.Core
import Proven.SafeSQL
%default total
-- A RawCondition makes the builder Raw even inside NOT and OR.
forged : Result SQLError (Query Checked)
forged = do
  a <- col "id"
  delete "users" (whereCondition
    (Not (Combine Or (Compare a Eq' (SQLInt 1)) (RawCondition "1 = 1" [])))
    (newBuilder PostgreSQL))
