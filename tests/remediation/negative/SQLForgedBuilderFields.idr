-- SPDX-License-Identifier: MPL-2.0
-- Copyright (c) 2026 Jonathan D.A. Jewell (hyperpolymath) <j.d.a.jewell@open.ac.uk>
module SQLForgedBuilderFields
import Proven.SafeSQL
%default total
-- The builder record is opaque: callers cannot write raw text into its fields.
forged : QueryBuilder Checked
forged = { joins := ["; DROP TABLE users"] } (newBuilder PostgreSQL)
