-- SPDX-License-Identifier: MPL-2.0
-- Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>
module SQLForgedCheckedQuery
import Proven.SafeSQL
%default total
-- Only Proven.SafeSQL.Builder can make a Query.
forged : Query Checked
forged = MkBuilt (sql PostgreSQL "DROP TABLE users" [])
