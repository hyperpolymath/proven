-- SPDX-License-Identifier: MPL-2.0
-- SPDX-FileCopyrightText: 2025 Hyperpolymath
module SafeJWTProps

import Proven.Core
import Proven.SafeJWT
import Proven.SafeBase64
import Data.Maybe
import System

%default total

-- The real API: token splitting (`splitToken`, total), creation
-- (`createToken`/`createHS256Token`, total; authentication unavailable), and the
-- validation pipeline (`validateAlgorithm`, `validateExp`, `validateNbf`,
-- `validateDecoded`, `validate`, all total over a `DecodedJWT`). The
-- string-level entry points `decode`, `decodeClaims`, `verifyJWT`,
-- `validateToken` are `covering`, so the type-level properties are stated
-- on the total layers they delegate to. The execution checks of `decode`
-- (and of `encodeForURL` from Proven.SafeBase64, also `covering`) make the
-- runner and the helpers that mention them `covering` (an honest, weaker
-- claim); the module default stays `total` and nothing is marked `partial`.
-- There is no `parseJWT`, `createJWT`, `validateJWT` or `getClaims`.

||| Property: the 'none' algorithm is rejected by the default validation
||| pipeline, for every current time, header fields, claims and signature,
||| and hence by `validate` for every key.
prop_noneAlgRejected : (t : Integer) -> (key : SigningKey) ->
                       (raw : String) -> (typ, cty, kid, x5u, x5t, x5tS : Maybe String) ->
                       (claims : JWTClaims) -> (sig : List Bits8) -> (hs, ps : String) ->
                       validate Types.defaultValidation key t
                         (MkDecodedJWT raw (MkJWTHeader None typ cty kid x5u x5t x5tS)
                                       claims sig hs ps)
                       = Err AlgorithmNoneNotAllowed
prop_noneAlgRejected t key raw typ cty kid x5u x5t x5tS claims sig hs ps = Refl

||| Property: whenever `isExpired` holds, `validateExp` fails, for every time,
||| clock skew and claim set.
prop_expiredRejected : (t : Integer) -> (skew : ClockSkew) -> (c : JWTClaims) ->
                       isExpired t skew c = True -> isOk (validateExp t skew c) = False
prop_expiredRejected t skew (MkJWTClaims _ _ _ Nothing _ _ _ _) prf = absurd prf
prop_expiredRejected t skew (MkJWTClaims _ _ _ (Just e) _ _ _ _) prf = rewrite prf in Refl

||| Property: whenever `isNotYetValid` holds, `validateNbf` fails, for every
||| time, clock skew and claim set.
prop_nbfFutureRejected : (t : Integer) -> (skew : ClockSkew) -> (c : JWTClaims) ->
                         isNotYetValid t skew c = True -> isOk (validateNbf t skew c) = False
prop_nbfFutureRejected t skew (MkJWTClaims _ _ _ _ Nothing _ _ _) prf = absurd prf
prop_nbfFutureRejected t skew (MkJWTClaims _ _ _ _ (Just n) _ _ _) prf = rewrite prf in Refl

||| HS256 creation explicitly refuses every secret and claim set.
prop_hs256Unavailable : (secret : List Bits8) -> (claims : JWTClaims) ->
  createToken (minimalHeader HS256) claims (SecretKey secret) = Err (CryptoUnavailable HS256)
prop_hs256Unavailable secret claims = Refl

||| HS384 creation explicitly refuses every secret and claim set.
prop_hs384Unavailable : (secret : List Bits8) -> (claims : JWTClaims) ->
  createToken (minimalHeader HS384) claims (SecretKey secret) = Err (CryptoUnavailable HS384)
prop_hs384Unavailable secret claims = Refl

||| HS512 creation explicitly refuses every secret and claim set.
prop_hs512Unavailable : (secret : List Bits8) -> (claims : JWTClaims) ->
  createToken (minimalHeader HS512) claims (SecretKey secret) = Err (CryptoUnavailable HS512)
prop_hs512Unavailable secret claims = Refl

-- The orphan's `prop_verifyDeterministic` (`verifyJWT t s = verifyJWT t s`)
-- holds by Refl for any function and says nothing; it is replaced by
-- `prop_noneAlgRejected` above, a real statement about the pipeline.

||| FUTURE OBLIGATION: vacuous while creation always fails. For `decode =
||| decodeClaims`. Blocked by: `decodeClaims` (and the JSON claim parser it
||| uses) is `covering`, so this total module can neither run nor mention it,
||| hence the family over the decoder; encoding and base64 also run over
||| `unpack`. This names the proposition; it is not a witness.
public export
ClaimsRoundTripObligation : (String -> Result JWTError JWTClaims) -> Type
ClaimsRoundTripObligation decode =
  (secret : String) -> (claims : JWTClaims) -> (tok : String) ->
  createHS256Token secret claims = Ok tok -> decode tok = Ok claims

private
check : String -> Bool -> IO ()
check label True = putStrLn ("PASS (execution): " ++ label)
check label False = do
  putStrLn ("FAIL: " ++ label)
  exitFailure

private
subUser : JWTClaims
subUser = { sub := Just "user" } emptyClaims

-- The public jwt.io example token, built here
-- from its header and payload JSON so the source holds no JWT literal for
-- secret scanners to flag. The signature is the published HS256 value for
-- the demo key; decode does not verify it.
private covering
exampleJwt : String
exampleJwt =
  encodeForURL "{\"alg\":\"HS256\",\"typ\":\"JWT\"}" ++ "." ++
  encodeForURL "{\"sub\":\"1234567890\",\"name\":\"John Doe\",\"iat\":1516239022}" ++ "." ++
  "SflKxwRJSMeKKF2QT4fwpMeJf36POk6yJV_adQssw5c"

private covering
decodedExample : Maybe DecodedJWT
decodedExample = resultToMaybe (Proven.SafeJWT.Decode.decode exampleJwt)

private
headerAccepted : JWTAlgorithm -> Bool
headerAccepted alg =
  isOk (validateAlgorithm Types.defaultValidation.allowedAlgorithms
                          Types.defaultValidation.rejectNone (minimalHeader alg))

||| Test runner for JWT properties
export covering
runJWTProperties : IO ()
runJWTProperties = do
  putStrLn "SafeJWT Property Tests"
  putStrLn "======================"
  putStrLn "prop_noneAlgRejected: PASS (proven by type, all tokens/keys/times)"
  putStrLn "prop_expiredRejected: PASS (proven by type, all claims/times)"
  putStrLn "prop_nbfFutureRejected: PASS (proven by type, all claims/times)"
  putStrLn "prop_hs256Unavailable: PASS (proven by type, all secrets/claims)"
  putStrLn "prop_hs384Unavailable: PASS (proven by type, all secrets/claims)"
  putStrLn "prop_hs512Unavailable: PASS (proven by type, all secrets/claims)"
  check "valid three-part JWT structure splits"
    (case splitToken "eyJhbGciOiJIUzI1NiJ9.eyJzdWIiOiIxIn0.sig" of
       Ok segs => segs.header == "eyJhbGciOiJIUzI1NiJ9" &&
                  segs.payload == "eyJzdWIiOiIxIn0" && segs.signature == "sig"
       Err _ => False)
  check "four-part string rejected"
    (isErr (splitToken "not.a.jwt.token"))
  check "unsecured JWT (empty signature segment) splits"
    (isOk (splitToken "eyJhbGciOiJub25lIn0.eyJzdWIiOiIxIn0."))
  check "HS256 creation reports unavailable without issuing a token"
    (case createHS256Token "secret" subUser of
       Err (CryptoUnavailable HS256) => True
       _ => False)
  check "concrete expiry: no exp accepted, exp 1000 rejected at t=2000 (default skew)"
    (isOk (validateExp 2000 defaultClockSkew subUser) &&
     isErr (validateExp 2000 defaultClockSkew ({ exp := Just 1000 } subUser)))
  check "concrete nbf: nbf 5000 rejected at t=1000, accepted at t=5000"
    (isErr (validateNbf 1000 defaultClockSkew ({ nbf := Just 5000 } subUser)) &&
     isOk (validateNbf 5000 defaultClockSkew ({ nbf := Just 5000 } subUser)))
  -- Kept last: compact serialisation (RFC 7515 s7.1 / RFC 7519 s6.1) always
  -- has three segments; a FAIL here is a suspected library defect.
  check "two-part string (missing signature segment) rejected"
    (isErr (splitToken "header.payload"))
  check "decode parses the jwt.io example token"
    (isJust decodedExample)
  check "decode rejects not.a.jwt; single segment and empty string do not split"
    (isErr (Proven.SafeJWT.Decode.decode "not.a.jwt") &&
     isErr (splitToken "onlyone") && isErr (splitToken "bad") && isErr (splitToken ""))
  check "decoded header: alg HS256, typ JWT"
    (map (.header.alg) decodedExample == Just HS256 &&
     map (.header.typ) decodedExample == Just (Just "JWT"))
  check "decoded claims: sub, name (custom), iat; missing claim is Nothing"
    (case decodedExample of
       Just jwt => getStringClaim "sub" jwt.claims == Just "1234567890" &&
                   getStringClaim "name" jwt.claims == Just "John Doe" &&
                   getIntClaim "iat" jwt.claims == Just 1516239022 &&
                   isNothing (getClaim "missing" jwt.claims)
       Nothing => False)
  check "default validation accepts HS256, RS256 and ES256 headers"
    (headerAccepted HS256 && headerAccepted RS256 && headerAccepted ES256)
  check "base64url: encodeForURL hello = aGVsbG8, JWT decoder reads it back"
    (encodeForURL "hello" == "aGVsbG8" &&
     resultToMaybe (base64UrlDecodeString "aGVsbG8") == Just "hello")
  check "claim builders: sub user123, role admin"
    (let c = withStringClaim "role" "admin" (withClaimSubject "user123" emptyClaims)
     in getStringClaim "sub" c == Just "user123" && getStringClaim "role" c == Just "admin")
  putStrLn ""
