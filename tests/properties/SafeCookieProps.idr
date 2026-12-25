-- SPDX-License-Identifier: MPL-2.0
-- SPDX-FileCopyrightText: 2025 Hyperpolymath
module SafeCookieProps

import Proven.Core
import Proven.SafeCookie
import Data.List
import Data.String
import System

%default total

-- Real API: `validName : String -> CookieResult CookieName`,
-- `validValue : String -> String -> CookieResult CookieValue`,
-- `validDomain`, `validPath`, `cookieWith : String -> String ->
-- CookieAttributes -> CookieResult Cookie`, attribute setters
-- (`httpOnly`, `secure`, `sameSite`, `maxAge`) and `build` (Set-Cookie).
-- The validators in SafeCookie.Parser are `export`, not `public export`, so
-- closed results do not reduce at the type level; the public-export
-- character predicates they rely on DO reduce and are proven below.

--------------------------------------------------------------------------------
-- Type-level proofs (public-export predicates from SafeCookie.Types)
--------------------------------------------------------------------------------

||| '=' and ';' are not cookie-name characters (validName rejects them).
prop_equalsNotNameChar : isValidNameChar '=' = False
prop_equalsNotNameChar = Refl

prop_semicolonNotNameChar : isValidNameChar ';' = False
prop_semicolonNotNameChar = Refl

||| A plain value has no injection character (validValue's gate).
prop_plainValueNoInjection : hasInjectionChar "abc123" = False
prop_plainValueNoInjection = Refl

||| Semicolon attribute smuggling is an injection.
prop_semicolonValueInjection : hasInjectionChar "value;HttpOnly" = True
prop_semicolonValueInjection = Refl

||| Header splitting via newline is an injection.
prop_newlineValueInjection : hasInjectionChar "value\nSet-Cookie: evil" = True
prop_newlineValueInjection = Refl

--------------------------------------------------------------------------------
-- Execution checks
--------------------------------------------------------------------------------

private
check : String -> Bool -> IO ()
check label True = putStrLn ("PASS (execution): " ++ label)
check label False = do
  putStrLn ("FAIL: " ++ label)
  exitFailure

||| Attributes with every optional flag off, so setters are observable.
private
bareAttrs : CookieAttributes
bareAttrs = { secure := False, httpOnly := False, sameSite := Nothing } defaultAttributes

private
cookieHas : (Cookie -> Bool) -> CookieResult Cookie -> Bool
cookieHas p (Ok c) = p c
cookieHas _ (Err _) = False

||| The (name, value) pairs of a parsed Cookie header, if it parsed.
private
pairsOf : CookieResult Cookies -> Maybe (List (String, String))
pairsOf r = map (map (\c => (c.name.name, c.value.value))) (resultToMaybe r)

||| Test runner for cookie properties
export
runCookieProperties : IO ()
runCookieProperties = do
  putStrLn "SafeCookie Property Tests"
  putStrLn "========================="
  putStrLn "prop_{equals,semicolon}NotNameChar: PASS (proven by type)"
  putStrLn "prop_plainValueNoInjection, prop_{semicolon,newline}ValueInjection: PASS (proven by type)"
  check "valid cookie name session_id" (isOk (validName "session_id"))
  check "empty cookie name fails" (isErr (validName ""))
  check "cookie name with '=' fails" (isErr (validName "name=value"))
  check "cookie name with ';' fails" (isErr (validName "name;evil"))
  check "valid cookie value abc123" (isOk (validValue "n" "abc123"))
  check "cookie value with ';' fails" (isErr (validValue "n" "value;HttpOnly"))
  check "cookie value with newline fails" (isErr (validValue "n" "value\nSet-Cookie: evil"))
  check "HttpOnly attribute set and emitted"
    (cookieHas (\c => c.attributes.httpOnly && isInfixOf "HttpOnly" (build c))
               (cookieWith "name" "value" (httpOnly bareAttrs)))
  check "HttpOnly absent when not requested"
    (cookieHas (\c => not (isInfixOf "HttpOnly" (build c)))
               (cookieWith "name" "value" bareAttrs))
  check "Secure attribute set and emitted"
    (cookieHas (\c => c.attributes.secure && isInfixOf "Secure" (build c))
               (cookieWith "name" "value" (secure bareAttrs)))
  check "SameSite=Strict attribute set and emitted"
    (cookieHas (\c => c.attributes.sameSite == Just Strict &&
                      isInfixOf "SameSite=Strict" (build c))
               (cookieWith "name" "value" (sameSite Strict bareAttrs)))
  check "SameSite=None without Secure rejected"
    (isErr (cookieWith "name" "value" (sameSite None bareAttrs)))
  check "domain validation: example.com accepted" (isOk (validDomain "example.com"))
  check "domain validation: consecutive dots rejected" (isErr (validDomain "a..com"))
  check "path validation: /api/v1 accepted" (isOk (validPath "/api/v1"))
  check "path validation: relative path rejected" (isErr (validPath "api/v1"))
  check "Max-Age 3600 accepted and emitted"
    (cookieHas (\c => c.attributes.maxAge == Just 3600 && isInfixOf "Max-Age=3600" (build c))
               (cookieWith "name" "value" (maxAge 3600 defaultAttributes)))
  -- Owner ruling 2026-11-18: zero or negative Max-Age means expire immediately
  -- (RFC 6265 s5.2.2); it is accepted and emitted as Max-Age=0, never negative.
  check "negative Max-Age accepted as expire-immediately and emitted as Max-Age=0"
    (cookieHas (\c => c.attributes.maxAge == Just 0 &&
                      isInfixOf "Max-Age=0" (build c) && not (isInfixOf "Max-Age=-" (build c)))
               (cookieWith "name" "value" (maxAge (-1) defaultAttributes)))
  check "zero Max-Age accepted and emitted as Max-Age=0"
    (cookieHas (\c => c.attributes.maxAge == Just 0 && isInfixOf "Max-Age=0" (build c))
               (cookieWith "name" "value" (maxAge 0 defaultAttributes)))
  check "a negative Max-Age set directly on the record is still rendered as 0"
    (cookieHas (\c => not (isInfixOf "Max-Age=-" (build c)))
               (cookieWith "name" "value" ({ maxAge := Just (-30) } defaultAttributes)))
  -- Moved from tests/unit/SafeCookieUnit.idr. There is no single-cookie
  -- `parseCookie`; `parse` reads a request Cookie header.
  check "parse single pairs: name=value, session=abc123, data=hello%20world, session=xyz789"
    (pairsOf (parse "name=value") == Just [("name", "value")] &&
     pairsOf (parse "session=abc123") == Just [("session", "abc123")] &&
     pairsOf (parse "data=hello%20world") == Just [("data", "hello%20world")] &&
     pairsOf (parse "session=xyz789") == Just [("session", "xyz789")])
  check "parse rejects a pair with an empty name: =value" (isErr (parse "=value"))
  -- Corrected expectations: the header parser reads an empty header as no
  -- cookies, and a pair without '=' as a name with an empty value
  -- (SafeCookie.Parser.parseCookieHeader: `if null rest then mkCookie .. ""`).
  check "parse: empty header -> no cookies; noequals -> name noequals with empty value"
    (pairsOf (parse "") == Just [] && pairsOf (parse "noequals") == Just [("noequals", "")])
  check "parse session=abc; user=john; theme=dark -> 3 cookies; session, user found; missing absent"
    (case resultToMaybe (parse "session=abc; user=john; theme=dark") of
       Just cs => length cs == 3 && getCookieValue cs "session" == Just "abc" &&
                  getCookieValue cs "user" == Just "john" && not (hasCookie cs "missing")
       Nothing => False)
  check "Path, Domain, Secure, HttpOnly, SameSite=Strict, Max-Age=3600 cookie builds with all attributes"
    (cookieHas (\c => build c == "session=abc123; Domain=example.com; Path=/; Max-Age=3600; Secure; HttpOnly; SameSite=Strict")
       (cookieWith "session" "abc123"
          (withMaxAge 3600 (withSameSite Strict (withHttpOnly (withSecure
            (withDomain "example.com" (withPath "/" bareAttrs))))))))
  check "Secure + HttpOnly + SameSite=Strict cookie accepted (isSecureCookie, preventsCsrf)"
    (cookieHas (\c => isSecureCookie c.attributes && preventsCsrf c.attributes)
       (cookieWith "session" "xyz" (withSameSite Strict (withHttpOnly (withSecure bareAttrs)))))
  putStrLn ""
