-- SPDX-License-Identifier: MPL-2.0
-- Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>
module SQLRetagRawBuilder
import Proven.SafeSQL
%default total
-- A Raw builder cannot be relabelled Checked.
forged : QueryBuilder Checked
forged = retag (selectExpr ["x"] (newBuilder PostgreSQL))
