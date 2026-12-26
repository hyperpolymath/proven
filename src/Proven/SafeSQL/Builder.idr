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
export
col : String -> Result SQLError ColumnRef
col name =
  case mkIdentifier name of
    Just ident => Ok (MkColumnRef Nothing ident Nothing)
    Nothing => Err (InvalidIdentifier name "Invalid column name")

||| Create a qualified column reference (table.column)
export
qualCol : String -> String -> Result SQLError ColumnRef
qualCol tableName colName = do
  tbl <- maybeToResult (InvalidIdentifier tableName "Invalid table name") (mkIdentifier tableName)
  c <- maybeToResult (InvalidIdentifier colName "Invalid column name") (mkIdentifier colName)
  Ok (MkColumnRef (Just tbl) c Nothing)

||| Create a column with alias
export
colAs : String -> String -> Result SQLError ColumnRef
colAs name alias = do
  c <- maybeToResult (InvalidIdentifier name "Invalid column name") (mkIdentifier name)
  a <- maybeToResult (InvalidIdentifier alias "Invalid alias") (mkIdentifier alias)
  Ok (MkColumnRef Nothing c (Just a))

||| Create a table reference
export
table : String -> Result SQLError TableRef
table name =
  case mkIdentifier name of
    Just ident => Ok (MkTableRef Nothing ident Nothing)
    Nothing => Err (InvalidIdentifier name "Invalid table name")

||| Create a table with schema
export
schemaTable : String -> String -> Result SQLError TableRef
schemaTable schema name = do
  s <- maybeToResult (InvalidIdentifier schema "Invalid schema name") (mkIdentifier schema)
  t <- maybeToResult (InvalidIdentifier name "Invalid table name") (mkIdentifier name)
  Ok (MkTableRef (Just s) t Nothing)

||| Create a table with alias
export
tableAs : String -> String -> Result SQLError TableRef
tableAs name alias = do
  t <- maybeToResult (InvalidIdentifier name "Invalid table name") (mkIdentifier name)
  a <- maybeToResult (InvalidIdentifier alias "Invalid alias") (mkIdentifier alias)
  Ok (MkTableRef Nothing t (Just a))

--------------------------------------------------------------------------------
-- Query Builder State
--------------------------------------------------------------------------------

||| Where the SQL text in a builder or query came from. `Checked`: every piece
||| was made by this module from identifiers quoted by quoteIdentifier,
||| placeholders and fixed keywords. `Raw`: some text came from the caller
||| (selectExpr, having, or a RawCondition or subquery condition).
public export
data Origin = Checked | Raw

||| Combine origins: one raw piece makes the whole thing raw.
public export
taint : Origin -> Origin -> Origin
taint Raw _ = Raw
taint Checked o = o

||| The origin of a condition.
public export
originOf : Condition -> Origin
originOf (RawCondition _ _) = Raw
originOf (SubqueryCondition _ _) = Raw
originOf (Combine _ l r) = taint (originOf l) (originOf r)
originOf (Not c) = originOf c
originOf _ = Checked

||| Query builder state - accumulates query parts. The constructor and fields
||| are private, so callers cannot write raw text into a builder or forge its
||| origin.
export
record QueryBuilder (o : Origin) where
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
export
newBuilder : SQLDialect -> QueryBuilder Checked
newBuilder d = MkQueryBuilder d [] Nothing [] [] [] [] [] Nothing Nothing [] []

||| Change the origin index. Private: only used to mark a builder Raw.
retag : QueryBuilder o -> QueryBuilder o2
retag (MkQueryBuilder d s f j w g h ob l off p n) = MkQueryBuilder d s f j w g h ob l off p n

||| A query rendered by this module. The constructor is private, so a
||| `Query Checked` can only come from builder calls that took no raw text.
export
record Query (o : Origin) where
  constructor MkBuilt
  builtQuery : ParameterizedQuery

||| The rendered query.
export
query : Query o -> ParameterizedQuery
query = builtQuery

--------------------------------------------------------------------------------
-- SELECT Clause
--------------------------------------------------------------------------------

||| Select all columns
export
selectAll : QueryBuilder o -> QueryBuilder o
selectAll qb = { selectCols := [Left "*"] } qb

||| Select specific columns
export
select : List String -> QueryBuilder o -> Result SQLError (QueryBuilder o)
select names qb = do
  refs <- traverse col names
  Ok ({ selectCols := map Right refs } qb)

||| Select with expressions (like COUNT(*), SUM(amount), etc.)
export
selectExpr : List String -> QueryBuilder o -> QueryBuilder Raw
selectExpr exprs qb = { selectCols := map Left exprs } (retag {o2 = Raw} qb)

||| Select column references
export
selectCols : List ColumnRef -> QueryBuilder o -> QueryBuilder o
selectCols cols qb = { selectCols := map Right cols } qb

||| Add DISTINCT
export
distinct : QueryBuilder o -> QueryBuilder o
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
export
from : String -> QueryBuilder o -> Result SQLError (QueryBuilder o)
from name qb = do
  t <- table name
  Ok ({ fromTable := Just t } qb)

||| Set the FROM table with alias
export
fromAs : String -> String -> QueryBuilder o -> Result SQLError (QueryBuilder o)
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
export
innerJoin : String -> String -> String -> String -> QueryBuilder o -> Result SQLError (QueryBuilder o)
innerJoin tableName tableAlias leftCol rightCol qb = do
  t <- tableAs tableName tableAlias
  lc <- maybeToResult (InvalidIdentifier leftCol "Invalid column") (mkIdentifier leftCol)
  rc <- maybeToResult (InvalidIdentifier rightCol "Invalid column") (mkIdentifier rightCol)
  let joinStr = "INNER JOIN " ++ renderTableRef qb.dialect t ++
                " ON " ++ quoteIdentifier qb.dialect lc ++ " = " ++ quoteIdentifier qb.dialect rc
  Ok ({ joins := qb.joins ++ [joinStr] } qb)

||| Add a LEFT JOIN
export
leftJoin : String -> String -> String -> String -> QueryBuilder o -> Result SQLError (QueryBuilder o)
leftJoin tableName tableAlias leftCol rightCol qb = do
  t <- tableAs tableName tableAlias
  lc <- maybeToResult (InvalidIdentifier leftCol "Invalid column") (mkIdentifier leftCol)
  rc <- maybeToResult (InvalidIdentifier rightCol "Invalid column") (mkIdentifier rightCol)
  let joinStr = "LEFT JOIN " ++ renderTableRef qb.dialect t ++
                " ON " ++ quoteIdentifier qb.dialect lc ++ " = " ++ quoteIdentifier qb.dialect rc
  Ok ({ joins := qb.joins ++ [joinStr] } qb)

||| Add a RIGHT JOIN
export
rightJoin : String -> String -> String -> String -> QueryBuilder o -> Result SQLError (QueryBuilder o)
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
export
whereEq : String -> SQLValue -> QueryBuilder o -> Result SQLError (QueryBuilder o)
whereEq colName val qb = do
  c <- col colName
  Ok ({ whereConditions := qb.whereConditions ++ [Compare c Eq' val]
      , params := qb.params ++ [val] } qb)

||| Add a WHERE condition: column <> value
export
whereNotEq : String -> SQLValue -> QueryBuilder o -> Result SQLError (QueryBuilder o)
whereNotEq colName val qb = do
  c <- col colName
  Ok ({ whereConditions := qb.whereConditions ++ [Compare c NotEq val]
      , params := qb.params ++ [val] } qb)

||| Add a WHERE condition: column < value
export
whereLt : String -> SQLValue -> QueryBuilder o -> Result SQLError (QueryBuilder o)
whereLt colName val qb = do
  c <- col colName
  Ok ({ whereConditions := qb.whereConditions ++ [Compare c Lt val]
      , params := qb.params ++ [val] } qb)

||| Add a WHERE condition: column <= value
export
whereLtEq : String -> SQLValue -> QueryBuilder o -> Result SQLError (QueryBuilder o)
whereLtEq colName val qb = do
  c <- col colName
  Ok ({ whereConditions := qb.whereConditions ++ [Compare c LtEq val]
      , params := qb.params ++ [val] } qb)

||| Add a WHERE condition: column > value
export
whereGt : String -> SQLValue -> QueryBuilder o -> Result SQLError (QueryBuilder o)
whereGt colName val qb = do
  c <- col colName
  Ok ({ whereConditions := qb.whereConditions ++ [Compare c Gt val]
      , params := qb.params ++ [val] } qb)

||| Add a WHERE condition: column >= value
export
whereGtEq : String -> SQLValue -> QueryBuilder o -> Result SQLError (QueryBuilder o)
whereGtEq colName val qb = do
  c <- col colName
  Ok ({ whereConditions := qb.whereConditions ++ [Compare c GtEq val]
      , params := qb.params ++ [val] } qb)

||| Add a WHERE LIKE condition
export
whereLike : String -> String -> QueryBuilder o -> Result SQLError (QueryBuilder o)
whereLike colName pattern qb = do
  c <- col colName
  let escapedPattern = escapeLikePattern qb.dialect pattern
  Ok ({ whereConditions := qb.whereConditions ++ [Compare c Like' (SQLText escapedPattern)]
      , params := qb.params ++ [SQLText escapedPattern] } qb)

||| Add a WHERE IS NULL condition
export
whereNull : String -> QueryBuilder o -> Result SQLError (QueryBuilder o)
whereNull colName qb = do
  c <- col colName
  Ok ({ whereConditions := qb.whereConditions ++ [Compare c IsNull' SQLNull] } qb)

||| Add a WHERE IS NOT NULL condition
export
whereNotNull : String -> QueryBuilder o -> Result SQLError (QueryBuilder o)
whereNotNull colName qb = do
  c <- col colName
  Ok ({ whereConditions := qb.whereConditions ++ [Compare c IsNotNull SQLNull] } qb)

||| Add a WHERE IN condition
export
whereIn : String -> List SQLValue -> QueryBuilder o -> Result SQLError (QueryBuilder o)
whereIn colName vals qb = do
  c <- col colName
  Ok ({ whereConditions := qb.whereConditions ++ [InList c vals]
      , params := qb.params ++ vals } qb)

||| Add a WHERE BETWEEN condition
export
whereBetween : String -> SQLValue -> SQLValue -> QueryBuilder o -> Result SQLError (QueryBuilder o)
whereBetween colName low high qb = do
  c <- col colName
  Ok ({ whereConditions := qb.whereConditions ++ [Between c low high]
      , params := qb.params ++ [low, high] } qb)

||| Add any WHERE condition, such as an OR of two comparisons. The builder
||| becomes Raw if the condition holds raw SQL text.
export
whereCondition : {o : Origin} -> (c : Condition) -> QueryBuilder o -> QueryBuilder (taint o (originOf c))
whereCondition c qb =
  { whereConditions := qb.whereConditions ++ [c] } (retag {o2 = taint o (originOf c)} qb)

--------------------------------------------------------------------------------
-- GROUP BY and HAVING
--------------------------------------------------------------------------------

||| Add GROUP BY columns
export
groupBy : List String -> QueryBuilder o -> Result SQLError (QueryBuilder o)
groupBy names qb = do
  cols <- traverse col names
  Ok ({ groupByCols := cols } qb)

||| Add a HAVING condition
export
having : String -> CompareOp -> SQLValue -> QueryBuilder o -> Result SQLError (QueryBuilder Raw)
having expr op val qb =
  Ok ({ havingConditions := qb.havingConditions ++ [RawCondition (expr ++ " " ++ show op) [val]]
      , params := qb.params ++ [val] } (retag {o2 = Raw} qb))

--------------------------------------------------------------------------------
-- ORDER BY
--------------------------------------------------------------------------------

||| Add ORDER BY ascending
export
orderByAsc : String -> QueryBuilder o -> Result SQLError (QueryBuilder o)
orderByAsc colName qb = do
  c <- col colName
  Ok ({ orderByCols := qb.orderByCols ++ [MkOrderSpec c Asc Nothing] } qb)

||| Add ORDER BY descending
export
orderByDesc : String -> QueryBuilder o -> Result SQLError (QueryBuilder o)
orderByDesc colName qb = do
  c <- col colName
  Ok ({ orderByCols := qb.orderByCols ++ [MkOrderSpec c Desc Nothing] } qb)

||| Add ORDER BY with NULLS FIRST/LAST
export
orderByWithNulls : String -> SortDir -> NullsOrder -> QueryBuilder o -> Result SQLError (QueryBuilder o)
orderByWithNulls colName dir nulls qb = do
  c <- col colName
  Ok ({ orderByCols := qb.orderByCols ++ [MkOrderSpec c dir (Just nulls)] } qb)

--------------------------------------------------------------------------------
-- LIMIT and OFFSET
--------------------------------------------------------------------------------

||| Set LIMIT
export
limit : Nat -> QueryBuilder o -> QueryBuilder o
limit n qb = { limitVal := Just n } qb

||| Set OFFSET
export
offset : Nat -> QueryBuilder o -> QueryBuilder o
offset n qb = { offsetVal := Just n } qb

||| Pagination helper (sets both LIMIT and OFFSET)
export
paginate : (page : Nat) -> (pageSize : Nat) -> QueryBuilder o -> QueryBuilder o
paginate page size qb =
  { limitVal := Just size
  , offsetVal := Just (page * size) } qb

||| SELECT COUNT(*) FROM table. COUNT(*) is fixed text, so the query is Checked.
export
countRows : SQLDialect -> String -> Result SQLError (Query Checked)
countRows dialect tableName = do
  tbl <- maybeToResult (InvalidIdentifier tableName "Invalid table name") (mkIdentifier tableName)
  Ok (MkBuilt $ MkQuery [Literal ("SELECT COUNT(*) FROM " ++ quoteIdentifier dialect tbl)] [] [] dialect)

--------------------------------------------------------------------------------
-- INSERT Builder
--------------------------------------------------------------------------------

||| Build an INSERT statement
export
insert : String -> List (String, SQLValue) -> SQLDialect -> Result SQLError (Query Checked)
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
  Ok (MkBuilt $ MkQuery [Literal sql] vals [] dialect)

||| Build a bulk INSERT statement
export
insertMany : String -> List String -> List (List SQLValue) -> SQLDialect -> Result SQLError (Query Checked)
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
  Ok (MkBuilt $ MkQuery [Literal sql] allVals [] dialect)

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
export
update : String -> List (String, SQLValue) -> QueryBuilder o -> Result SQLError (Query o)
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
  Ok (MkBuilt $ MkQuery [Literal sql] (setVals ++ whereVals) qb.namedParams qb.dialect)

--------------------------------------------------------------------------------
-- DELETE Builder
--------------------------------------------------------------------------------

||| Build a DELETE statement
export
delete : String -> QueryBuilder o -> Result SQLError (Query o)
delete tableName qb = do
  tbl <- maybeToResult (InvalidIdentifier tableName "Invalid table name") (mkIdentifier tableName)
  (conds, whereVals, _) <- renderConditions qb.dialect 0 qb.whereConditions
  let sql = "DELETE FROM " ++ quoteIdentifier qb.dialect tbl ++ clause "WHERE" conds
  Ok (MkBuilt $ MkQuery [Literal sql] whereVals qb.namedParams qb.dialect)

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
export
build : QueryBuilder o -> Result SQLError (Query o)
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
      Ok (MkBuilt $ MkQuery [Literal sql] (whereVals ++ havingVals) qb.namedParams qb.dialect)
  where
    renderGroupBy : QueryBuilder o -> String
    renderGroupBy builder =
      let cols = map (\c => quoteIdentifier builder.dialect c.columnName) builder.groupByCols
      in " GROUP BY " ++ joinBy ", " cols

    renderOrderBy : QueryBuilder o -> String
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

    renderLimit : QueryBuilder o -> String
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

--------------------------------------------------------------------------------
-- Common Query Patterns
--------------------------------------------------------------------------------
-- These build their text only from identifiers passed through quoteIdentifier,
-- placeholders and fixed keywords, so they return Checked queries. They live in this module
-- because only this module can make a Query.

||| SELECT COUNT(*) FROM table WHERE col = value
export
countWhere : SQLDialect -> String -> String -> SQLValue -> Result SQLError (Query Checked)
countWhere dialect tableName col val = do
  tbl <- maybeToResult (InvalidIdentifier tableName "Invalid table name") (mkIdentifier tableName)
  c <- maybeToResult (InvalidIdentifier col "Invalid column name") (mkIdentifier col)
  Ok (MkBuilt $ MkQuery
        [Literal ("SELECT COUNT(*) FROM " ++ quoteIdentifier dialect tbl ++
                  " WHERE " ++ quoteIdentifier dialect c ++ " = " ++
                  paramPlaceholder dialect 0)]
        [val] [] dialect)

||| SELECT EXISTS(SELECT 1 FROM table WHERE col = value)
export
exists : SQLDialect -> String -> String -> SQLValue -> Result SQLError (Query Checked)
exists dialect tableName col val = do
  tbl <- maybeToResult (InvalidIdentifier tableName "Invalid table name") (mkIdentifier tableName)
  c <- maybeToResult (InvalidIdentifier col "Invalid column name") (mkIdentifier col)
  Ok (MkBuilt $ MkQuery
        [Literal ("SELECT EXISTS(SELECT 1 FROM " ++ quoteIdentifier dialect tbl ++
                  " WHERE " ++ quoteIdentifier dialect c ++ " = " ++
                  paramPlaceholder dialect 0 ++ ")")]
        [val] [] dialect)

||| UPSERT (INSERT ... ON CONFLICT) for PostgreSQL
export
upsertPostgres : String -> List String -> List (String, SQLValue) ->
                 Result SQLError (Query Checked)
upsertPostgres _ _ [] = Err (InvalidQuery "UPSERT needs at least one column")
upsertPostgres tableName conflictCols colVals = do
  tbl <- maybeToResult (InvalidIdentifier tableName "Invalid table name") (mkIdentifier tableName)
  cols <- traverse (\(n, _) => maybeToResult (InvalidIdentifier n "Invalid column") (mkIdentifier n)) colVals
  conflicts <- traverse (\n => maybeToResult (InvalidIdentifier n "Invalid conflict column") (mkIdentifier n)) conflictCols
  let q = quoteIdentifier PostgreSQL
      -- UPDATE SET clause for non-conflict columns
      updateCols = filter (\c => not (identifierName c `elem` conflictCols)) cols
      updateParts = map (\c => q c ++ " = EXCLUDED." ++ q c) updateCols
      updateClause = if null updateParts then "DO NOTHING" else "DO UPDATE SET " ++ joinBy ", " updateParts
      text = "INSERT INTO " ++ q tbl ++
             " (" ++ joinBy ", " (map q cols) ++ ") VALUES (" ++
             joinBy ", " (placeholders PostgreSQL 0 (length colVals)) ++ ") ON CONFLICT (" ++
             joinBy ", " (map q conflicts) ++ ") " ++ updateClause
  Ok (MkBuilt $ MkQuery [Literal text] (map snd colVals) [] PostgreSQL)

||| UPSERT (INSERT ... ON DUPLICATE KEY) for MySQL
export
upsertMySQL : String -> List (String, SQLValue) -> Result SQLError (Query Checked)
upsertMySQL _ [] = Err (InvalidQuery "UPSERT needs at least one column")
upsertMySQL tableName colVals = do
  tbl <- maybeToResult (InvalidIdentifier tableName "Invalid table name") (mkIdentifier tableName)
  cols <- traverse (\(n, _) => maybeToResult (InvalidIdentifier n "Invalid column") (mkIdentifier n)) colVals
  let q = quoteIdentifier MySQL
      updateParts = map (\c => q c ++ " = VALUES(" ++ q c ++ ")") cols
      text = "INSERT INTO " ++ q tbl ++
             " (" ++ joinBy ", " (map q cols) ++ ") VALUES (" ++
             joinBy ", " (placeholders MySQL 0 (length colVals)) ++ ") ON DUPLICATE KEY UPDATE " ++
             joinBy ", " updateParts
  Ok (MkBuilt $ MkQuery [Literal text] (map snd colVals) [] MySQL)

--------------------------------------------------------------------------------
-- Transaction Helpers (Query Construction Only)
--------------------------------------------------------------------------------

||| A fixed statement with no parameters.
fixed : SQLDialect -> String -> Query Checked
fixed dialect text = MkBuilt (MkQuery [Literal text] [] [] dialect)

||| Begin transaction query
export
beginTransaction : SQLDialect -> Query Checked
beginTransaction MSSQL = fixed MSSQL "BEGIN TRANSACTION"
beginTransaction dialect = fixed dialect "BEGIN"

||| Commit transaction query
export
commitTransaction : SQLDialect -> Query Checked
commitTransaction dialect = fixed dialect "COMMIT"

||| Rollback transaction query
export
rollbackTransaction : SQLDialect -> Query Checked
rollbackTransaction dialect = fixed dialect "ROLLBACK"

||| Savepoint query
export
savepoint : SQLDialect -> String -> Result SQLError (Query Checked)
savepoint dialect name = do
  ident <- maybeToResult (InvalidIdentifier name "Invalid savepoint name") (mkIdentifier name)
  Ok $ fixed dialect $ case dialect of
    MSSQL => "SAVE TRANSACTION " ++ quoteIdentifier dialect ident
    _ => "SAVEPOINT " ++ quoteIdentifier dialect ident

||| Rollback to savepoint query
export
rollbackToSavepoint : SQLDialect -> String -> Result SQLError (Query Checked)
rollbackToSavepoint dialect name = do
  ident <- maybeToResult (InvalidIdentifier name "Invalid savepoint name") (mkIdentifier name)
  Ok $ fixed dialect $ case dialect of
    MSSQL => "ROLLBACK TRANSACTION " ++ quoteIdentifier dialect ident
    _ => "ROLLBACK TO SAVEPOINT " ++ quoteIdentifier dialect ident
