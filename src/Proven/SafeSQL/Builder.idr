-- SPDX-License-Identifier: MPL-2.0
||| Fluent query builder DSL for safe SQL construction
|||
||| This module provides a type-safe DSL for building SQL queries
||| without risk of SQL injection attacks.
module Proven.SafeSQL.Builder

import Proven.Core
import Proven.SafeSQL.Types
import Proven.SafeSQL.Params
import Data.List
import Data.String

%default total

--------------------------------------------------------------------------------
-- Column and Table References
--------------------------------------------------------------------------------

||| Create a column reference
public export
col : String -> Result SQLError ColumnRef
col name =
  case mkIdentifier name of
    Just ident => Ok (MkColumnRef Nothing ident Nothing)
    Nothing => Err (InvalidIdentifier name "Invalid column name")

||| Create a qualified column reference (table.column)
public export
qualCol : String -> String -> Result SQLError ColumnRef
qualCol tableName colName = do
  tbl <- maybeToResult (InvalidIdentifier tableName "Invalid table name") (mkIdentifier tableName)
  c <- maybeToResult (InvalidIdentifier colName "Invalid column name") (mkIdentifier colName)
  Ok (MkColumnRef (Just tbl) c Nothing)

||| Create a column with alias
public export
colAs : String -> String -> Result SQLError ColumnRef
colAs name alias = do
  c <- maybeToResult (InvalidIdentifier name "Invalid column name") (mkIdentifier name)
  a <- maybeToResult (InvalidIdentifier alias "Invalid alias") (mkIdentifier alias)
  Ok (MkColumnRef Nothing c (Just a))

||| Create a table reference
public export
table : String -> Result SQLError TableRef
table name =
  case mkIdentifier name of
    Just ident => Ok (MkTableRef Nothing ident Nothing)
    Nothing => Err (InvalidIdentifier name "Invalid table name")

||| Create a table with schema
public export
schemaTable : String -> String -> Result SQLError TableRef
schemaTable schema name = do
  s <- maybeToResult (InvalidIdentifier schema "Invalid schema name") (mkIdentifier schema)
  t <- maybeToResult (InvalidIdentifier name "Invalid table name") (mkIdentifier name)
  Ok (MkTableRef (Just s) t Nothing)

||| Create a table with alias
public export
tableAs : String -> String -> Result SQLError TableRef
tableAs name alias = do
  t <- maybeToResult (InvalidIdentifier name "Invalid table name") (mkIdentifier name)
  a <- maybeToResult (InvalidIdentifier alias "Invalid alias") (mkIdentifier alias)
  Ok (MkTableRef Nothing t (Just a))

--------------------------------------------------------------------------------
-- Query Builder State
--------------------------------------------------------------------------------

||| Query builder state - accumulates query parts
public export
record QueryBuilder where
  constructor MkQueryBuilder
  dialect : SQLDialect
  selectCols : List (Either String ColumnRef)  -- Left for expressions like COUNT(*)
  fromTable : Maybe TableRef
  joins : List String  -- Rendered join clauses
  whereConditions : List Condition
  groupByCols : List ColumnRef
  havingConditions : List Condition
  orderByCols : List OrderSpec
  limitVal : Maybe Nat
  offsetVal : Maybe Nat
  params : List SQLValue
  namedParams : List (String, SQLValue)

||| Create a new query builder
public export
newBuilder : SQLDialect -> QueryBuilder
newBuilder d = MkQueryBuilder d [] Nothing [] [] [] [] [] Nothing Nothing [] []

--------------------------------------------------------------------------------
-- SELECT Clause
--------------------------------------------------------------------------------

||| Select all columns
public export
selectAll : QueryBuilder -> QueryBuilder
selectAll qb = { selectCols := [Left "*"] } qb

||| Select specific columns
public export
select : List String -> QueryBuilder -> Result SQLError QueryBuilder
select names qb = do
  refs <- traverse col names
  Ok ({ selectCols := map Right refs } qb)

||| Select with expressions (like COUNT(*), SUM(amount), etc.)
public export
selectExpr : List String -> QueryBuilder -> QueryBuilder
selectExpr exprs qb = { selectCols := map Left exprs } qb

||| Select column references
public export
selectCols : List ColumnRef -> QueryBuilder -> QueryBuilder
selectCols cols qb = { selectCols := map Right cols } qb

||| Add DISTINCT
public export
distinct : QueryBuilder -> QueryBuilder
distinct qb =
  case qb.selectCols of
    [] => { selectCols := [Left "DISTINCT *"] } qb
    (Left s :: rest) =>
      if isPrefixOf "DISTINCT" s
        then qb
        else { selectCols := Left ("DISTINCT " ++ s) :: rest } qb
    cols => { selectCols := Left "DISTINCT" :: cols } qb

--------------------------------------------------------------------------------
-- FROM Clause
--------------------------------------------------------------------------------

||| Set the FROM table
public export
from : String -> QueryBuilder -> Result SQLError QueryBuilder
from name qb = do
  t <- table name
  Ok ({ fromTable := Just t } qb)

||| Set the FROM table with alias
public export
fromAs : String -> String -> QueryBuilder -> Result SQLError QueryBuilder
fromAs name alias qb = do
  t <- tableAs name alias
  Ok ({ fromTable := Just t } qb)

--------------------------------------------------------------------------------
-- JOIN Clauses
--------------------------------------------------------------------------------

||| Render a table reference
renderTableRef : SQLDialect -> TableRef -> String
renderTableRef d tref =
  let schema = case tref.schemaName of
                 Just s => quoteIdentifier d s ++ "."
                 Nothing => ""
      name = quoteIdentifier d tref.tableName
      alias = case tref.alias of
                Just a => " AS " ++ quoteIdentifier d a
                Nothing => ""
  in schema ++ name ++ alias

||| Add an INNER JOIN
public export
innerJoin : String -> String -> String -> String -> QueryBuilder -> Result SQLError QueryBuilder
innerJoin tableName tableAlias leftCol rightCol qb = do
  t <- tableAs tableName tableAlias
  lc <- maybeToResult (InvalidIdentifier leftCol "Invalid column") (mkIdentifier leftCol)
  rc <- maybeToResult (InvalidIdentifier rightCol "Invalid column") (mkIdentifier rightCol)
  let joinStr = "INNER JOIN " ++ renderTableRef qb.dialect t ++
                " ON " ++ quoteIdentifier qb.dialect lc ++ " = " ++ quoteIdentifier qb.dialect rc
  Ok ({ joins := qb.joins ++ [joinStr] } qb)

||| Add a LEFT JOIN
public export
leftJoin : String -> String -> String -> String -> QueryBuilder -> Result SQLError QueryBuilder
leftJoin tableName tableAlias leftCol rightCol qb = do
  t <- tableAs tableName tableAlias
  lc <- maybeToResult (InvalidIdentifier leftCol "Invalid column") (mkIdentifier leftCol)
  rc <- maybeToResult (InvalidIdentifier rightCol "Invalid column") (mkIdentifier rightCol)
  let joinStr = "LEFT JOIN " ++ renderTableRef qb.dialect t ++
                " ON " ++ quoteIdentifier qb.dialect lc ++ " = " ++ quoteIdentifier qb.dialect rc
  Ok ({ joins := qb.joins ++ [joinStr] } qb)

||| Add a RIGHT JOIN
public export
rightJoin : String -> String -> String -> String -> QueryBuilder -> Result SQLError QueryBuilder
rightJoin tableName tableAlias leftCol rightCol qb = do
  t <- tableAs tableName tableAlias
  lc <- maybeToResult (InvalidIdentifier leftCol "Invalid column") (mkIdentifier leftCol)
  rc <- maybeToResult (InvalidIdentifier rightCol "Invalid column") (mkIdentifier rightCol)
  let joinStr = "RIGHT JOIN " ++ renderTableRef qb.dialect t ++
                " ON " ++ quoteIdentifier qb.dialect lc ++ " = " ++ quoteIdentifier qb.dialect rc
  Ok ({ joins := qb.joins ++ [joinStr] } qb)

--------------------------------------------------------------------------------
-- WHERE Clause
--------------------------------------------------------------------------------

||| Add a WHERE condition: column = value
public export
whereEq : String -> SQLValue -> QueryBuilder -> Result SQLError QueryBuilder
whereEq colName val qb = do
  c <- col colName
  Ok ({ whereConditions := qb.whereConditions ++ [Compare c Eq' val]
      , params := qb.params ++ [val] } qb)

||| Add a WHERE condition: column <> value
public export
whereNotEq : String -> SQLValue -> QueryBuilder -> Result SQLError QueryBuilder
whereNotEq colName val qb = do
  c <- col colName
  Ok ({ whereConditions := qb.whereConditions ++ [Compare c NotEq val]
      , params := qb.params ++ [val] } qb)

||| Add a WHERE condition: column < value
public export
whereLt : String -> SQLValue -> QueryBuilder -> Result SQLError QueryBuilder
whereLt colName val qb = do
  c <- col colName
  Ok ({ whereConditions := qb.whereConditions ++ [Compare c Lt val]
      , params := qb.params ++ [val] } qb)

||| Add a WHERE condition: column <= value
public export
whereLtEq : String -> SQLValue -> QueryBuilder -> Result SQLError QueryBuilder
whereLtEq colName val qb = do
  c <- col colName
  Ok ({ whereConditions := qb.whereConditions ++ [Compare c LtEq val]
      , params := qb.params ++ [val] } qb)

||| Add a WHERE condition: column > value
public export
whereGt : String -> SQLValue -> QueryBuilder -> Result SQLError QueryBuilder
whereGt colName val qb = do
  c <- col colName
  Ok ({ whereConditions := qb.whereConditions ++ [Compare c Gt val]
      , params := qb.params ++ [val] } qb)

||| Add a WHERE condition: column >= value
public export
whereGtEq : String -> SQLValue -> QueryBuilder -> Result SQLError QueryBuilder
whereGtEq colName val qb = do
  c <- col colName
  Ok ({ whereConditions := qb.whereConditions ++ [Compare c GtEq val]
      , params := qb.params ++ [val] } qb)

||| Add a WHERE LIKE condition
public export
whereLike : String -> String -> QueryBuilder -> Result SQLError QueryBuilder
whereLike colName pattern qb = do
  c <- col colName
  let escapedPattern = escapeLikePattern qb.dialect pattern
  Ok ({ whereConditions := qb.whereConditions ++ [Compare c Like' (SQLText escapedPattern)]
      , params := qb.params ++ [SQLText escapedPattern] } qb)

||| Add a WHERE IS NULL condition
public export
whereNull : String -> QueryBuilder -> Result SQLError QueryBuilder
whereNull colName qb = do
  c <- col colName
  Ok ({ whereConditions := qb.whereConditions ++ [Compare c IsNull' SQLNull] } qb)

||| Add a WHERE IS NOT NULL condition
public export
whereNotNull : String -> QueryBuilder -> Result SQLError QueryBuilder
whereNotNull colName qb = do
  c <- col colName
  Ok ({ whereConditions := qb.whereConditions ++ [Compare c IsNotNull SQLNull] } qb)

||| Add a WHERE IN condition
public export
whereIn : String -> List SQLValue -> QueryBuilder -> Result SQLError QueryBuilder
whereIn colName vals qb = do
  c <- col colName
  Ok ({ whereConditions := qb.whereConditions ++ [InList c vals]
      , params := qb.params ++ vals } qb)

||| Add a WHERE BETWEEN condition
public export
whereBetween : String -> SQLValue -> SQLValue -> QueryBuilder -> Result SQLError QueryBuilder
whereBetween colName low high qb = do
  c <- col colName
  Ok ({ whereConditions := qb.whereConditions ++ [Between c low high]
      , params := qb.params ++ [low, high] } qb)

--------------------------------------------------------------------------------
-- GROUP BY and HAVING
--------------------------------------------------------------------------------

||| Add GROUP BY columns
public export
groupBy : List String -> QueryBuilder -> Result SQLError QueryBuilder
groupBy names qb = do
  cols <- traverse col names
  Ok ({ groupByCols := cols } qb)

||| Add a HAVING condition
public export
having : String -> CompareOp -> SQLValue -> QueryBuilder -> Result SQLError QueryBuilder
having expr op val qb =
  Ok ({ havingConditions := qb.havingConditions ++ [RawCondition (expr ++ " " ++ show op) [val]]
      , params := qb.params ++ [val] } qb)

--------------------------------------------------------------------------------
-- ORDER BY
--------------------------------------------------------------------------------

||| Add ORDER BY ascending
public export
orderByAsc : String -> QueryBuilder -> Result SQLError QueryBuilder
orderByAsc colName qb = do
  c <- col colName
  Ok ({ orderByCols := qb.orderByCols ++ [MkOrderSpec c Asc Nothing] } qb)

||| Add ORDER BY descending
public export
orderByDesc : String -> QueryBuilder -> Result SQLError QueryBuilder
orderByDesc colName qb = do
  c <- col colName
  Ok ({ orderByCols := qb.orderByCols ++ [MkOrderSpec c Desc Nothing] } qb)

||| Add ORDER BY with NULLS FIRST/LAST
public export
orderByWithNulls : String -> SortDir -> NullsOrder -> QueryBuilder -> Result SQLError QueryBuilder
orderByWithNulls colName dir nulls qb = do
  c <- col colName
  Ok ({ orderByCols := qb.orderByCols ++ [MkOrderSpec c dir (Just nulls)] } qb)

--------------------------------------------------------------------------------
-- LIMIT and OFFSET
--------------------------------------------------------------------------------

||| Set LIMIT
public export
limit : Nat -> QueryBuilder -> QueryBuilder
limit n qb = { limitVal := Just n } qb

||| Set OFFSET
public export
offset : Nat -> QueryBuilder -> QueryBuilder
offset n qb = { offsetVal := Just n } qb

||| Pagination helper (sets both LIMIT and OFFSET)
public export
paginate : (page : Nat) -> (pageSize : Nat) -> QueryBuilder -> QueryBuilder
paginate page size qb =
  { limitVal := Just size
  , offsetVal := Just (page * size) } qb

--------------------------------------------------------------------------------
-- INSERT Builder
--------------------------------------------------------------------------------

||| Build an INSERT statement
public export
insert : String -> List (String, SQLValue) -> SQLDialect -> Result SQLError ParameterizedQuery
insert tableName colVals dialect = do
  tbl <- maybeToResult (InvalidIdentifier tableName "Invalid table name") (mkIdentifier tableName)
  cols <- traverse (\(n, _) => maybeToResult (InvalidIdentifier n "Invalid column") (mkIdentifier n)) colVals
  let colNames = map (quoteIdentifier dialect) cols
      paramCount = length colVals
      placeholders = map (paramPlaceholder dialect) [0 .. minus paramCount 1]
      sql = "INSERT INTO " ++ quoteIdentifier dialect tbl ++
            " (" ++ joinBy ", " colNames ++ ") VALUES (" ++
            joinBy ", " placeholders ++ ")"
      vals = map snd colVals
  Ok (MkQuery [Literal sql] vals [] dialect)

||| Build a bulk INSERT statement
public export
insertMany : String -> List String -> List (List SQLValue) -> SQLDialect -> Result SQLError ParameterizedQuery
insertMany tableName colNames rows dialect = do
  tbl <- maybeToResult (InvalidIdentifier tableName "Invalid table name") (mkIdentifier tableName)
  cols <- traverse (\n => maybeToResult (InvalidIdentifier n "Invalid column") (mkIdentifier n)) colNames
  let quotedCols = map (quoteIdentifier dialect) cols
      colCount = length colNames
      makeRow : Nat -> List SQLValue -> String
      makeRow startIdx vals =
        let placeholders = map (paramPlaceholder dialect) [startIdx .. startIdx + minus colCount 1]
        in "(" ++ joinBy ", " placeholders ++ ")"
      rowStrs = fst (foldl (\(acc, idx), row => (acc ++ [makeRow idx row], idx + colCount)) ([], 0) rows)
      sql = "INSERT INTO " ++ quoteIdentifier dialect tbl ++
            " (" ++ joinBy ", " quotedCols ++ ") VALUES " ++
            joinBy ", " rowStrs
      allVals = concat rows
  Ok (MkQuery [Literal sql] allVals [] dialect)

--------------------------------------------------------------------------------
-- Condition Rendering
--------------------------------------------------------------------------------

||| Render a column reference inside a condition (aliases are not rendered).
renderCondColumn : SQLDialect -> ColumnRef -> String
renderCondColumn d cref =
  case cref.tableName of
    Just t => quoteIdentifier d t ++ "." ++ quoteIdentifier d cref.columnName
    Nothing => quoteIdentifier d cref.columnName

||| `count` consecutive placeholders, the first numbered `start`.
placeholders : SQLDialect -> (start : Nat) -> (count : Nat) -> List String
placeholders _ _ Z = []
placeholders d start (S k) = paramPlaceholder d start :: placeholders d (S start) k

||| Operators that compare two operands (so not IS NULL, IS NOT NULL, IN, NOT IN).
binaryOp : CompareOp -> Bool
binaryOp IsNull' = False
binaryOp IsNotNull = False
binaryOp In' = False
binaryOp NotIn = False
binaryOp _ = True

||| Render one condition with its placeholders numbered from `next`.
|||
||| Returns the SQL text, the values for its placeholders in placeholder order,
||| and the next free placeholder index. The values come from the condition
||| itself, so each placeholder has exactly one value and the two cannot drift
||| apart, whatever order the builder calls were made in.
export
renderCondition : SQLDialect -> (next : Nat) -> Condition ->
                  Result SQLError (String, List SQLValue, Nat)
renderCondition d next (Compare c IsNull' _) =
  Ok (renderCondColumn d c ++ " IS NULL", [], next)
renderCondition d next (Compare c IsNotNull _) =
  Ok (renderCondColumn d c ++ " IS NOT NULL", [], next)
renderCondition d next (Compare c In' v) =
  Ok (renderCondColumn d c ++ " IN (" ++ paramPlaceholder d next ++ ")", [v], S next)
renderCondition d next (Compare c NotIn v) =
  Ok (renderCondColumn d c ++ " NOT IN (" ++ paramPlaceholder d next ++ ")", [v], S next)
renderCondition d next (Compare c op v) =
  Ok (renderCondColumn d c ++ " " ++ show op ++ " " ++ paramPlaceholder d next, [v], S next)
renderCondition d next (CompareColumns a op b) =
  if binaryOp op
    then Ok (renderCondColumn d a ++ " " ++ show op ++ " " ++ renderCondColumn d b, [], next)
    else Err (InvalidQuery ("Operator " ++ show op ++ " cannot compare two columns"))
renderCondition d next (Combine op l r) = do
  (ls, lv, n1) <- renderCondition d next l
  (rs, rv, n2) <- renderCondition d n1 r
  Ok ("(" ++ ls ++ " " ++ show op ++ " " ++ rs ++ ")", lv ++ rv, n2)
renderCondition d next (Not c) = do
  (s, vs, n) <- renderCondition d next c
  Ok ("NOT (" ++ s ++ ")", vs, n)
renderCondition _ _ (SubqueryCondition _ _) =
  Err (InvalidQuery "Subquery conditions are not supported by the query builder")
renderCondition d next (RawCondition expr []) = Ok (expr, [], next)
renderCondition d next (RawCondition expr vals) =
  Ok (expr ++ " " ++ joinBy ", " (placeholders d next (length vals)), vals, next + length vals)
renderCondition _ _ (InList _ []) = Err (InvalidQuery "IN needs at least one value")
renderCondition d next (InList c vals) =
  Ok (renderCondColumn d c ++ " IN (" ++ joinBy ", " (placeholders d next (length vals)) ++ ")",
      vals, next + length vals)
renderCondition d next (Between c low high) =
  Ok (renderCondColumn d c ++ " BETWEEN " ++ paramPlaceholder d next ++
      " AND " ++ paramPlaceholder d (S next), [low, high], S (S next))

||| Render a list of conditions in order, numbering placeholders from `next`.
export
renderConditions : SQLDialect -> (next : Nat) -> List Condition ->
                   Result SQLError (List String, List SQLValue, Nat)
renderConditions _ next [] = Ok ([], [], next)
renderConditions d next (c :: cs) = do
  (s, vs, n1) <- renderCondition d next c
  (ss, vss, n2) <- renderConditions d n1 cs
  Ok (s :: ss, vs ++ vss, n2)

--------------------------------------------------------------------------------
-- Placeholder bookkeeping
--------------------------------------------------------------------------------

||| A successful bind of Result came from a successful first step.
okBind : {x : Result e a} -> {0 f : a -> Result e b} -> (x >>= f) = Ok y ->
         (v : a ** (x = Ok v, f v = Ok y))
okBind {x = Ok v} prf = (v ** (Refl, prf))
okBind {x = Err _} Refl impossible

okInjective : Ok {e} a = Ok b -> a = b
okInjective Refl = Refl

||| Length of an append is the sum of the lengths.
lengthAppend : (xs, ys : List a) -> length (xs ++ ys) = length xs + length ys
lengthAppend [] ys = Refl
lengthAppend (x :: xs) ys = cong S (lengthAppend xs ys)

||| Two steps that each advance the index by the values they bind advance it
||| by all of those values together.
advanceTwice : (n : Nat) -> (lv, rv : List SQLValue) ->
               n1 = n + length lv -> n2 = n1 + length rv ->
               n2 = n + length (lv ++ rv)
advanceTwice n lv rv h1 h2 =
  rewrite lengthAppend lv rv in
  rewrite plusAssociative n (length lv) (length rv) in
  rewrite sym h1 in h2

||| renderCondition numbers its placeholders without gaps or reuse: the next
||| free index is the start index plus the number of values it bound. This is
||| about the index bookkeeping only; the property tests check the rendered
||| text.
export
renderConditionAdvances : (d : SQLDialect) -> (n : Nat) -> (c : Condition) ->
  {0 s : String} -> {vs : List SQLValue} -> {m : Nat} ->
  renderCondition d n c = Ok (s, vs, m) -> m = n + length vs
renderConditionAdvances d n (Compare c IsNull' _) Refl = sym (plusZeroRightNeutral n)
renderConditionAdvances d n (Compare c IsNotNull _) Refl = sym (plusZeroRightNeutral n)
renderConditionAdvances d n (Compare c In' v) Refl = plusCommutative 1 n
renderConditionAdvances d n (Compare c NotIn v) Refl = plusCommutative 1 n
renderConditionAdvances d n (Compare c Eq' v) Refl = plusCommutative 1 n
renderConditionAdvances d n (Compare c NotEq v) Refl = plusCommutative 1 n
renderConditionAdvances d n (Compare c Lt v) Refl = plusCommutative 1 n
renderConditionAdvances d n (Compare c LtEq v) Refl = plusCommutative 1 n
renderConditionAdvances d n (Compare c Gt v) Refl = plusCommutative 1 n
renderConditionAdvances d n (Compare c GtEq v) Refl = plusCommutative 1 n
renderConditionAdvances d n (Compare c Like' v) Refl = plusCommutative 1 n
renderConditionAdvances d n (Compare c NotLike v) Refl = plusCommutative 1 n
renderConditionAdvances d n (Compare c ILike v) Refl = plusCommutative 1 n
renderConditionAdvances d n (CompareColumns a op b) prf with (binaryOp op)
  renderConditionAdvances d n (CompareColumns a op b) Refl | True = sym (plusZeroRightNeutral n)
  renderConditionAdvances d n (CompareColumns a op b) Refl | False impossible
renderConditionAdvances d n (Combine op l r) prf with (okBind prf)
  _ | ((ls, lv, n1) ** (pl, rest)) with (okBind rest)
    _ | ((rs, rv, n2) ** (pr, fin)) =
      let tup = okInjective fin
          eVs : (lv ++ rv = vs) = cong (\t => fst (snd t)) tup
          eM : (n2 = m) = cong (\t => snd (snd t)) tup
      in rewrite sym eVs in rewrite sym eM in
         advanceTwice n lv rv (renderConditionAdvances d n l pl)
                              (renderConditionAdvances d n1 r pr)
renderConditionAdvances d n (Not c) prf with (okBind prf)
  _ | ((cs, cv, n1) ** (pc, fin)) =
      let tup = okInjective fin
          eVs : (cv = vs) = cong (\t => fst (snd t)) tup
          eM : (n1 = m) = cong (\t => snd (snd t)) tup
      in rewrite sym eVs in rewrite sym eM in renderConditionAdvances d n c pc
renderConditionAdvances d n (SubqueryCondition _ _) Refl impossible
renderConditionAdvances d n (RawCondition expr []) Refl = sym (plusZeroRightNeutral n)
renderConditionAdvances d n (RawCondition expr (v :: rest)) Refl = Refl
renderConditionAdvances d n (InList _ []) Refl impossible
renderConditionAdvances d n (InList c (v :: rest)) Refl = Refl
renderConditionAdvances d n (Between c low high) Refl = plusCommutative 2 n

||| The same holds for a list of conditions, so the WHERE placeholders of an
||| UPDATE start after its SET placeholders and end at the last bound value.
export
renderConditionsAdvances : (d : SQLDialect) -> (n : Nat) -> (cs : List Condition) ->
  {0 ss : List String} -> {vs : List SQLValue} -> {m : Nat} ->
  renderConditions d n cs = Ok (ss, vs, m) -> m = n + length vs
renderConditionsAdvances d n [] Refl = sym (plusZeroRightNeutral n)
renderConditionsAdvances d n (c :: cs) prf with (okBind prf)
  _ | ((s1, v1, n1) ** (p1, rest)) with (okBind rest)
    _ | ((ss2, v2, n2) ** (p2, fin)) =
      let tup = okInjective fin
          eVs : (v1 ++ v2 = vs) = cong (\t => fst (snd t)) tup
          eM : (n2 = m) = cong (\t => snd (snd t)) tup
      in rewrite sym eVs in rewrite sym eM in
         advanceTwice n v1 v2 (renderConditionAdvances d n c p1)
                              (renderConditionsAdvances d n1 cs p2)

||| " <keyword> c1 AND c2 ...", or "" when there are no conditions.
clause : String -> List String -> String
clause _ [] = ""
clause keyword conds = " " ++ keyword ++ " " ++ joinBy " AND " conds

--------------------------------------------------------------------------------
-- UPDATE Builder
--------------------------------------------------------------------------------

||| Build an UPDATE statement. The SET values take the first placeholders and
||| the WHERE conditions the ones after them.
public export
update : String -> List (String, SQLValue) -> QueryBuilder -> Result SQLError ParameterizedQuery
update _ [] _ = Err (InvalidQuery "UPDATE needs at least one column to set")
update tableName setCols qb = do
  tbl <- maybeToResult (InvalidIdentifier tableName "Invalid table name") (mkIdentifier tableName)
  cols <- traverse (\(n, _) => maybeToResult (InvalidIdentifier n "Invalid column") (mkIdentifier n)) setCols
  let setVals = map snd setCols
      setParts = zipWith (\c, p => quoteIdentifier qb.dialect c ++ " = " ++ p)
                         cols (placeholders qb.dialect 0 (length setVals))
  (conds, whereVals, _) <- renderConditions qb.dialect (length setVals) qb.whereConditions
  let sql = "UPDATE " ++ quoteIdentifier qb.dialect tbl ++
            " SET " ++ joinBy ", " setParts ++ clause "WHERE" conds
  Ok (MkQuery [Literal sql] (setVals ++ whereVals) qb.namedParams qb.dialect)

--------------------------------------------------------------------------------
-- DELETE Builder
--------------------------------------------------------------------------------

||| Build a DELETE statement
public export
delete : String -> QueryBuilder -> Result SQLError ParameterizedQuery
delete tableName qb = do
  tbl <- maybeToResult (InvalidIdentifier tableName "Invalid table name") (mkIdentifier tableName)
  (conds, whereVals, _) <- renderConditions qb.dialect 0 qb.whereConditions
  let sql = "DELETE FROM " ++ quoteIdentifier qb.dialect tbl ++ clause "WHERE" conds
  Ok (MkQuery [Literal sql] whereVals qb.namedParams qb.dialect)

--------------------------------------------------------------------------------
-- Build SELECT Query
--------------------------------------------------------------------------------

||| Render a column reference
renderColRef : SQLDialect -> Either String ColumnRef -> String
renderColRef _ (Left expr) = expr
renderColRef d (Right cref) =
  let tbl = case cref.tableName of
              Just t => quoteIdentifier d t ++ "."
              Nothing => ""
      name = quoteIdentifier d cref.columnName
      alias = case cref.alias of
                Just a => " AS " ++ quoteIdentifier d a
                Nothing => ""
  in tbl ++ name ++ alias

||| Build the final SELECT query. WHERE placeholders come first, then HAVING.
public export
build : QueryBuilder -> Result SQLError ParameterizedQuery
build qb =
  case qb.fromTable of
    Nothing => Err (InvalidQuery "No FROM table specified")
    Just tbl => do
      (whereConds, whereVals, afterWhere) <- renderConditions qb.dialect 0 qb.whereConditions
      (havingConds, havingVals, _) <- renderConditions qb.dialect afterWhere qb.havingConditions
      let selectPart = if null qb.selectCols
                         then "SELECT *"
                         else "SELECT " ++ joinBy ", " (map (renderColRef qb.dialect) qb.selectCols)
          fromPart = " FROM " ++ renderTableRef qb.dialect tbl
          joinPart = if null qb.joins then "" else " " ++ joinBy " " qb.joins
          groupPart = if null qb.groupByCols then "" else renderGroupBy qb
          orderPart = if null qb.orderByCols then "" else renderOrderBy qb
          limitPart = renderLimit qb
          sql = selectPart ++ fromPart ++ joinPart ++ clause "WHERE" whereConds ++
                groupPart ++ clause "HAVING" havingConds ++ orderPart ++ limitPart
      Ok (MkQuery [Literal sql] (whereVals ++ havingVals) qb.namedParams qb.dialect)
  where
    renderGroupBy : QueryBuilder -> String
    renderGroupBy builder =
      let cols = map (\c => quoteIdentifier builder.dialect c.columnName) builder.groupByCols
      in " GROUP BY " ++ joinBy ", " cols

    renderOrderBy : QueryBuilder -> String
    renderOrderBy builder =
      let specs = map renderSpec builder.orderByCols
      in " ORDER BY " ++ joinBy ", " specs
      where
        renderSpec : OrderSpec -> String
        renderSpec spec =
          let col = quoteIdentifier builder.dialect spec.column.columnName
              dir = show spec.direction
              nulls = case spec.nullsOrder of
                        Just n => " " ++ show n
                        Nothing => ""
          in col ++ " " ++ dir ++ nulls

    renderLimit : QueryBuilder -> String
    renderLimit builder =
      let lim = case builder.limitVal of
                  Just n => " LIMIT " ++ show n
                  Nothing => ""
          off = case builder.offsetVal of
                  Just n => " OFFSET " ++ show n
                  Nothing => ""
      in case builder.dialect of
           MSSQL => case (builder.limitVal, builder.offsetVal) of
                      (Just l, Just o) => " OFFSET " ++ show o ++ " ROWS FETCH NEXT " ++ show l ++ " ROWS ONLY"
                      (Just l, Nothing) => " OFFSET 0 ROWS FETCH NEXT " ++ show l ++ " ROWS ONLY"
                      _ => ""
           _ => lim ++ off
