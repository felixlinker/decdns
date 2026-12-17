{-# LANGUAGE ViewPatterns #-}
{-# LANGUAGE TupleSections #-}
module DNS.SEC.VerificationSpec (tests) where

import Data.List (uncons)
import Data.Word (Word16)

import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, (@?=), testCase)
import Test.Tasty.QuickCheck
  ( Gen
  , Property
  , chooseInt
  , counterexample
  , elements
  , forAll
  , oneof
  , testProperty, chooseAny, suchThat
  )
import DNS.SEC.Crypto
  ( AlgorithmType (..), algorithmFromMnemonic, rsaPk, ecdsaPk, ecdsaSig
  , DigestType (SHA256)
  , NSEC3DigestType (NSEC3_SHA1)
  )
import Parsing.Bytes (base32Hex, base64, hex)
import qualified Data.ByteString as BS
import Text.Parsec (runParser)
import Util.Bytes (toHex, word16)

import DNS.Record
import DNS.SEC.Keys
import DNS.SEC.Verification
import DNS.Name (Name, Named (Named))
import DNS.NameSpec (mkName)
import qualified DNS.RecordType as RT
import Data.Maybe (fromMaybe, isJust, isNothing)

thd :: (a, b, c) -> c
thd (_, _, c) = c

tests :: TestTree
tests =
  testGroup
    "DNS.SEC.Keys"
    [ testGroup "key tag" (zipWith (testKeyTag . show) [0 :: Int, 1..] dnskeyTestCases)
    , testGroup "key digest" (zipWith (testKeyDigest . show) [0 :: Int, 1..] (filter (not . null . thd) dnskeyTestCases))
    , testGroup "NSEC3 hash" (zipWith (testNSEC3Hash . show) [0 :: Int, 1..] nsec3Vectors)
    , testGroup "supported ciphersuites" (map testAlgorithmVector algorithmVectors)
    , testCase "decodes both RSA exponent length encodings" $ do
        let exponentBytes = BS.replicate 257 1
            modulus = BS.replicate 258 3
        assertBool "short exponent length" $ isJust $ rsaPk (BS.pack [1, 3, 17])
        assertBool "extended exponent length" $ isJust $ rsaPk (BS.singleton 0 <> word16 (257 :: Int) <> exponentBytes <> modulus)
    , testCase "rejects malformed RSA keys" $
        mapM_ (\bytes -> assertBool (show bytes) (isNothing (rsaPk bytes)))
          [BS.empty, BS.pack [0], BS.pack [0, 1], BS.pack [0, 0, 1, 3, 17], BS.pack [2, 3], BS.pack [1, 3], BS.pack [1, 0, 17], BS.pack [1, 3, 0], BS.pack [1, 2, 17], BS.pack [1, 3, 3]]
    , testCase "rejects invalid ECDSA points and lengths" $
        mapM_ (\(alg, size) -> do
          assertBool "off-curve point" $ isNothing $ ecdsaPk alg (BS.replicate size 0)
          assertBool "truncated point" $ isNothing $ ecdsaPk alg (BS.replicate (size - 1) 1)
          assertBool "truncated signature" $ isNothing $ ecdsaSig alg (BS.replicate (size - 1) 1)
          assertBool "oversized signature" $ isNothing $ ecdsaSig alg (BS.replicate (size + 1) 1))
          [(ECDSAP256SHA256, 64), (ECDSAP384SHA384, 96)]
    , testCase "verifies signatures from the static signed zones" testSignedZones
    , testProperty "rejects a modified RRSIG or incomplete RRset" propRejectsMutatedVector
    ]

type KeyTestCase = (Record String, Word16, String)  -- DNSKEY, key tag, SHA256 digest

parseBase64 :: String -> BS.ByteString
parseBase64 = either undefined id . runParser base64 () "<tests>"

parseHex :: String -> BS.ByteString
parseHex = either undefined id . runParser hex () "<tests>"

parseBase32Hex :: String -> BS.ByteString
parseBase32Hex = either undefined id . runParser base32Hex () "<tests>"

r :: [String] -> Type -> Record String
r n = record (mkName n) . RData (Just IN) 100

-- TODO: I see four test cases but the test suite only seems to run one
dnskeyTestCases :: [KeyTestCase]
dnskeyTestCases =
  [ ( r ["com", "", ""] $ DNSKEY comZsk
    , 23099
    , "")
  , ( r ["com", ""] $ DNSKEY comKsk
    , 24978
    , "")
  , ( r ["a", "com", ""] $ DNSKEY aComZsk
    , 30814
    , "")
  , ( r ["a", "com", ""] $ DNSKEY aComKsk
    , 59726
    , "BAFD7C691EB978754C2CA32C5697AC4B21C8DC6534DA5EFDFBE9A7B17882501B") ]

testKeyTag :: String -> KeyTestCase -> TestTree
testKeyTag label (Named _ (rtype -> DNSKEY k), expectedTag, _) = testCase label $
  keyTag k @?= expectedTag
testKeyTag _ _ = undefined

testKeyDigest :: String -> KeyTestCase -> TestTree
testKeyDigest label (Named owner (rtype -> DNSKEY k), _, expectedDigest) = testCase label $
  toHex <$> keyDigest owner SHA256 k @?= Just expectedDigest
testKeyDigest _ _ = undefined

type SignatureVector = (Name String, [Type], RRSIGData BS.ByteString, DNSKEYData)

testSignedZones :: IO ()
testSignedZones = mapM_ verifyVector signatureVectors
  where
    verifyVector (owner, rrset, sig, key) =
      assertBool
        ("signature verification failed for " ++ show owner ++ " " ++ show (_typeCovered sig))
        (verifySignature owner rrset sig key)

propRejectsMutatedVector :: Property
propRejectsMutatedVector =
  forAll (elements signatureVectors) $ \original ->
    forAll (mutateSignatureVector original) $ \(owner, rrset, sig, key) ->
      counterexample ("mutated vector still verified: " ++ show (owner, rrset, sig, key)) $
        not (verifySignature owner rrset sig key)

mutateSignatureVector :: SignatureVector -> Gen SignatureVector
mutateSignatureVector (owner, rrset, sig, key) =
  oneof
    [ (owner, rrset, , key) <$> mutateRRSIG sig
    , do
      rrset' <- dropOne rrset
      return (owner, rrset', sig, key)
    ]

mutateRRSIG :: RRSIGData BS.ByteString -> Gen (RRSIGData BS.ByteString)
mutateRRSIG sig =
  oneof
    [ (\x -> sig { _typeCovered = x }) <$> differentRecordType (_typeCovered sig)
    , (\x -> sig { _signatureAlgorithm = x }) <$> elements (filter (/= _signatureAlgorithm sig) supportedAlgorithms)
    , pure sig { _labels = _labels sig + 1 }
    , pure sig { _originalTTL = _originalTTL sig + 1 }
    , pure sig { _signatureExpiration = _signatureExpiration sig + 1 }
    , pure sig { _signatureInception = _signatureInception sig + 1 }
    , pure sig { _verificationKeyTag = _verificationKeyTag sig + 1 }
    , pure sig { _signersName = differentName (_signersName sig) }
    , (\x -> sig { _signature = x }) <$> byteFlip (_signature sig)
    ]

differentName :: Name String -> Name String
differentName name
  | name == comName = aComName
  | otherwise = comName

differentRecordType :: RT.Type -> Gen RT.Type
differentRecordType typ = elements (filter (/= typ) RT.allTypes)

dropOne :: [a] -> Gen [a]
dropOne l = do
  i <- chooseInt (0, length l - 1)
  let (prefix, suffix) = splitAt i l
  let (_, suffix') = fromMaybe undefined $ uncons suffix
  return $ prefix ++ suffix'

byteFlip :: BS.ByteString -> Gen BS.ByteString
byteFlip bytes = do
  byteIndex <- chooseInt (0, BS.length bytes - 1)
  let (prefix, suffix) = BS.splitAt byteIndex bytes
  -- choice of byteIndex ensures that suffix is non-empty
  let (h, t) = fromMaybe undefined $ BS.uncons suffix
  byte' <- suchThat chooseAny (/= h)
  return $ prefix <> BS.singleton byte' <> t

signatureVectors :: [SignatureVector]
signatureVectors = algorithmVectors ++
  [ vector comName [soa ns1Name] RT.SOA 1 1200 23099 comName comZsk
      "Zudwp50+lG2UoUgg+dQwrEdbYBPu/6JvmO9dJE58XE8seqNAQvWl4JL0d7il/YOQsrV4lAyNfHlZvzTZ7rDvZg=="
  , vector comName [NSEC (NSECData aComName [RT.SOA, RT.RRSIG, RT.NSEC, RT.DNSKEY])] RT.NSEC 1 0 23099 comName comZsk
      "nswb0Ix/dCBI+y31MoZhoWoxJYGVW5t22c+/Fi+UnhtF5yQamKHm3KOJXiYkVxOyZQS8lSr0J9cgGILbXfIf3g=="
  , vector comName [DNSKEY comZsk, DNSKEY comKsk] RT.DNSKEY 1 1200 23099 comName comZsk
      "5GEccqRu3p/gf2VuPGr7tN40S+vDppqbyldfP5EaDPalhCo9SWVHy+50HvwEXMrqMI4EBOwqSDnFJc2hr8YnSw=="
  , vector comName [DNSKEY comZsk, DNSKEY comKsk] RT.DNSKEY 1 1200 24978 comName comKsk
      "orNm/I5iRFBBNHLTSPG712KhV4gh6/VjQFBdxHM/lqwfA81asy+lC1AznHsc2WWlZ1h2bXrexrKfP2Ngj7xqeg=="
  , vector aComName [DS (DSData 59726 ECDSAP256SHA256 SHA256 aComDigest)] RT.DS 2 1200 23099 comName comZsk
      "TZEsjl0wTWXTJ8On50DV1WmsOsje/5Gx1dP89xmt7vgq73q1XnMeF9tae6ocIUsnu1RSas1XXaqIhRpyiK1uRg=="
  , vector aComName [NSEC (NSECData ns1Name [RT.NS, RT.DS, RT.RRSIG, RT.NSEC])] RT.NSEC 2 0 23099 comName comZsk
      "bK1rYhCk9zXCm7GunxGmodpu3X+DBP0sHDmQYotNhvlpoL6eZMYw7ymp8IQ3mZ8pTbZmuzR82K5lLQpOZV+Kaw=="
  , vector ns1Name [A (read "1.2.3.4")] RT.A 2 1200 23099 comName comZsk
      "3XdYvOXShYuZLCZ5wHEY/faPPJBAOt0UCNiLtPNCHqi9XegqQmJcz/rES40y+KYA9hrwfXJ2fCUIHgNcCPoKfA=="
  , vector ns1Name [NSEC (NSECData ns2Name [RT.A, RT.RRSIG, RT.NSEC])] RT.NSEC 2 0 23099 comName comZsk
      "fXUPVnTSGY5m+lJ+ENLTmfOHpBhq0Y/VvazJ6dC7scZ+iDpzwdL61Isl6wCbF5EqIrnpRejI50FiS4W6cxH00g=="
  , vector ns2Name [A (read "4.5.6.7")] RT.A 2 1200 23099 comName comZsk
      "byZ0YAt1dgdHxVUPoMGCpj/1So7bR2PCakaT/Ll97DP44bvkExW2Z1kq9nVXDh5Qfcpz65lP9mAUrVQiQ4juSQ=="
  , vector ns2Name [NSEC (NSECData comName [RT.A, RT.RRSIG, RT.NSEC])] RT.NSEC 2 0 23099 comName comZsk
      "Pdm2XQ2CFdvop2kkxcsnCPh9T2ouCO5cLcFPmQMOuTavHP5T1O28075HT3W77k6GUsVh2MNDnYZ7e9BHaKnlAA=="
  , vector aComName [soa ns2Name] RT.SOA 2 1200 30814 aComName aComZsk
      "Ne2VNOMCBogf6920EM6k0gt5t/PJA/BufL/5P0vxhvlYe1qPB1p1JDYJeI8QoSVtt3nBnGfcXU13ZuaVwvT7+g=="
  , vector aComName [A (read "8.9.10.11")] RT.A 2 1200 30814 aComName aComZsk
      "lRat5+VG8t5hH7tTdFa6kbnmH1ZhYW0sxLn5RespS39gNw19KBaRpLVas6gunRUlpj09of//FARF/zJU+Znwyw=="
  , vector aComName [NSEC (NSECData aComName [RT.A, RT.SOA, RT.RRSIG, RT.NSEC, RT.DNSKEY])] RT.NSEC 2 0 30814 aComName aComZsk
      "4JOKAiVGKxHbOk9YRJhIZbb0C1ND7dBkQQfhPULhFZUGplKCxKu5uNTRRzo41HqwiXIJ6wz8AbITCVNm7NjLyA=="
  , vector aComName [DNSKEY aComZsk, DNSKEY aComKsk] RT.DNSKEY 2 1200 30814 aComName aComZsk
      "waRQ7SaQ+Qp6MBE5dtQ1BJ4etYuH1tDalYLHXc7G/BMCHdopW00bZL0BRE+8M8XvPAzUvDWALC0c/qGwimTwYA=="
  , vector aComName [DNSKEY aComZsk, DNSKEY aComKsk] RT.DNSKEY 2 1200 59726 aComName aComKsk
      "5Q30z9xuwO9inJvXuLh5xqXFBr6zTCSEaMhJ5v3fxVb2cAnXDHWiUHsw9ADLTTkuo7+nTMjoT83Hxaa2lun0kw=="
  ]

vector :: Name String -> [Type] -> RT.Type -> Int -> Int -> Int -> Name String -> DNSKEYData -> String -> SignatureVector
vector owner rrset covered labels ttl tag signer key signature =
  ( owner
  , rrset
  , RRSIGData covered ECDSAP256SHA256 labels ttl signatureExpiration signatureInception tag signer (parseBase64 signature)
  , key
  )

soa :: Name String -> Type
soa mname = SOA mname exampleName 0 0 0 0 0

signatureExpiration, signatureInception :: Int
signatureExpiration = 1783775562
signatureInception = 1781183562

comName, aComName, ns1Name, ns2Name, exampleName :: Name String
comName = mkName ["com", ""]
aComName = mkName ["a", "com", ""]
ns1Name = mkName ["ns1", "com", ""]
ns2Name = mkName ["ns2", "com", ""]
exampleName = mkName ["example", "com", ""]

comZsk, comKsk, aComZsk, aComKsk :: DNSKEYData
comZsk = dnskey 256 "ZMpXruovycFOC7+ebNH5sG+Gir52Skfa7RkkaEYMi662o3XCMTdQE3NiPdADM4MPKx/FJxjpscuPPeA+cxpTOA=="
comKsk = dnskey 257 "LlZrrBEO3dkRiacwuiG/b3uXuztOrWKwDqwHs+Pj0QVyD3ec1UMFhiwceoDeopWdlri6S+Sa932tV5hHx+rU2g=="
aComZsk = dnskey 256 "9hQ+LE+VB2kZp9PqZp7X2JMf6ioKoqYqqPf9gs5cV1UVLay+DAKXle++Da8AAKIoeiQyKgMQC/JpdfLYirUbVg=="
aComKsk = dnskey 257 "2iBXCSBo2Dvk4eEPxxdfogVY5J0Woop4tpS6RD27va9od/QOpb5dbBKlI4gMNljr47o9rRruikkUpyEFnJ1DiA=="

dnskey :: Int -> String -> DNSKEYData
dnskey flags = DNSKEYData (dnsKeyFlagsFromInt flags) ECDSAP256SHA256 . parseBase64

aComDigest :: BS.ByteString
aComDigest = parseHex "BAFD7C691EB978754C2CA32C5697AC4B21C8DC6534DA5EFDFBE9A7B17882501B"

type NSEC3HashVector = (Name String, BS.ByteString)

testNSEC3Hash :: String -> NSEC3HashVector -> TestTree
testNSEC3Hash label (name, expectedHash) = testCase label $
  nsec3Hash nsec3Data name @?= expectedHash

nsec3Data :: NSEC3Data
nsec3Data = NSEC3Data NSEC3_SHA1 [] 12 (parseHex "aabbccdd") BS.empty []

-- Source: https://datatracker.ietf.org/doc/html/rfc5155#appendix-A
nsec3Vectors :: [NSEC3HashVector]
nsec3Vectors =
  [ (mkName ["example", ""], parseBase32Hex "0p9mhaveqvm6t7vbl5lop2u3t2rp3tom")
  , (mkName ["a", "example", ""], parseBase32Hex "35mthgpgcu1qg68fab165klnsnk3dpvl")
  , (mkName ["ai", "example", ""], parseBase32Hex "gjeqe526plbf1g8mklp59enfd789njgi")
  , (mkName ["ns1", "example", ""], parseBase32Hex "2t7b4g4vsa5smi47k61mv5bv1a22bojr")
  , (mkName ["ns2", "example", ""], parseBase32Hex "q04jkcevqvmu85r014c7dkba38o0ji5r")
  , (mkName ["w", "example", ""], parseBase32Hex "k8udemvp1j2f7eg6jebps17vp3n8i58h")
  , (mkName ["*", "w", "example", ""], parseBase32Hex "r53bq7cc2uvmubfu5ocmm6pers9tk9en")
  , (mkName ["x", "w", "example", ""], parseBase32Hex "b4um86eghhds6nea196smvmlo4ors995")
  , (mkName ["y", "w", "example", ""], parseBase32Hex "ji6neoaepv8b5o6k4ev33abha8ht9fgc")
  , (mkName ["x", "y", "w", "example", ""], parseBase32Hex "2vptu5timamqttgl4luu9kg21e0aor3s")
  , (mkName ["xx", "example", ""], parseBase32Hex "t644ebqk9bibcna874givr6joj62mlhv")
  , (mkName ["2t7b4g4vsa5smi47k61mv5bv1a22bojr", "example", ""], parseBase32Hex "kohar7mbb8dc2ce8a9qvl8hon4k53uhi")
  ]

-- Static vectors generated with Python cryptography from a canonical
-- example.com. A RRset. Verification does not generate or sign test data.
algorithmVectors :: [SignatureVector]
algorithmVectors =
  [ algorithmVector RSASHA1 20566
    "AwEAAZUQmUlQC3rb8vd8MjJla74sMTycZtgs8O37SVW1jkhkx+TXBEjshl+7sn2HjfJ1ZFwhh9ihXACZGgPuM1io0VaYGSzxK1KaL4dR5RC8Kzfas2US7eQNZySLdI9d5rTfkQHNqs74uq3ehOEgQdgG2AUZLumn2LQ/D8/3NX1oujW3ITzkdUjDYTplmr3FS8P1uhZmPhWFOEBEsOMtI+7COz9QEv4G8270CIWbbjo850J0GhS3d2esNm/7Fua7VzOdMbztUznqa1cYtHFgsj4JDbG9DDTPrPwnFL/O/ixrw0HkVN6Mn0qzRcwNV6k0dmldXx1nWfbsPnmoCL4PLmbcB9c="
    "j4Lj03hB0prQdlV1Lg4E5CD0QwaEXfdKLWF/LSJZ3nYh1+u0go1Ep2IHN1v07Td2XGnewA1wLp837JN5x1dnrL9riIfIVo0u/sPBoE2YULN6sx2IWpdPdteOgSc1H1Szz1sXqaA08sH6/diZLB7kERmX09rnLMU++QIffw/Yt0nJrRYK9lmUav+tFLr2bfDF99Z07BXIMTAupluZOeTtpIzi9A3zJ7jATaGUoTILPfkO4SGdGiP/XEMfsKRGswufdBw798Fp8MKWGy5znPkEngeOkKJi1zvVhOMw9eIc9O4pB+hzwkDtsi6AUYjAdDq2APUiYed8C5kk/7hiOYdfQA==",
    algorithmVector RSASHA1_NSEC3_SHA1 64385
    "AwEAAa8Ki1AKLf4RxYvKPWdso8bJd461XIPeO5V0tN9/QzeN+zfmOYta51YPeLS61tbdiogpj4eusO4JIYoaBkcg4Uu79IwBDpx302gEr2evF1p4e5eCbQOmIV2sjBRUbG3kHIgnFLgKQBN8wSzAUstqvh2a2zDaO+ro4uCpNBgkz31rJsHSgwjE69hZ9GDPJP5tEMPc8bMlR7RckuHAJ+HaYiAvBugf8LTndaJ587266E7/uwwL6brF5NNxE68qagLIdhy+foxeicjto7BoOYF1vNedPNuUi8Gf5jPoXHrg5QHGY5xW5RxbkUoYBDBmO9QPlA/sGIaFmZOtFo2HGbZIrO8="
    "PdhlRA7MI3zmMnGeX2GWmahhYbOPlYHM3C+RgXa1NHB8uIzB+vv9Crr9nYZTmqY4eZwfe92mefIUJJ2lSv9YauuegLKUgLrXtZ4nHt/Vfgbj0GZRL59n3nFPLSfVlEk5qG9oORbyDJzaRDepSaKeLxKwwWFFM5GsVrZhdZ6NaXwy1GJiBVpfgB5xwsBWMlltpgkhouZ7esEcasnK/RGFF9PZV05K9I80fHoXeMXzilZMchPzYiOGDgGF/Wrutw9LqLaMdj0+diSDUB4UKKMG2oOY+bi5U9VW4qJavPvLvduownhz7optyNHrIeMRVnv9YcEbng1YmB745dQurXFRuQ==",
    algorithmVector RSASHA256 17773
    "AwEAAZQ2ef0nFuNJBJAQymln8FIPhEKiWbxTKm4wVy2Y1WgPgYX7Fc3hOqNrHAkzQLdkdo9NWucRELdPh/haylgcaTbk38R8k4FTUEBDEWRgqVndAO/h2H+z4sfSbppprWvStBT6U14WP9y5GNmW9lPGoGdfVwwJoBM2dr703P2sj1J24orgMwrYD2JcQO/e+RGqYw74qESDP/QPpJ3tKwo685ndDyT/4oBECai5vTBz+VARt/k6f/NHpE3g36PmAkPO4V+KGwmG5DA6MFYeswhFdrUhi2rTJ7inLfBcMMe4J8erbe2eeKB0txemYAmPjgHn6YDtWQuCHhBbyzsqbVfGVHc="
    "jVBdTF0xDdXg+p7PZb4iVFafIWwRFkjTKskHZT3Ad9xXYYZ+U5UEym4d9zqnGGA2jgZVYvC4r0JgL8sRjPuWxhiILvD5gXXwlLikHS+nV/7RSfIKeHs5S5ElxwjKJog/wKDg/J1EIIaahqxkm/sc07p0na/PpzvJaDtIcstvl6IbPewaudx83Pk1OzWo9O+GVUjjrZSoiOMlpOPD5BExKc0xwnwqlhLBfpcZso2I2i7E2EkeOdmjKcdKctWtK7ncR0y/gsSM27dFj+yqI2yx5Dmo7HH3GgNwWHHzwW9cRRC3ZJwLj6Lv/+vueAR10ltJicRiPWIL3Z33n6nrvabE6A==",
    algorithmVector RSASHA512 62373
    "AwEAAbIipuziFbcmDH7+U/0fy+O61pIG5TdUZFi7hwEb5UPRoDiSrcJXikv9fuGKDTruAKGIrDWAKo6aWBX9FjXaz1Qjt4WsI44cG/DRQhmwQ+Q6TCjxW+tdyZaMI0Duql/g1Raxu2Tg44DApQVEsKIT0Qs2dv5axft89f6UWqTZGyofjTQVnW14r5YjFODn2Y7NqK3uY1uXGfYF/Di7R3GUCvXwbsLab8WB9PqI0hCBqHvENR9ckSyduy2pIjKC4MWHew8ptVXZucqA42fP3EwKbgq3IG+IJcTgKZQK1wOKyj0hXgMTsWHCd4t5lVCwBP/0Gqxx2ojqcrLYIKNMuRtWlO0="
    "RAbVfwM0eWB3vrObAkPXtO9f0jFoYZyO43XUxioInPgKwrETk2PyViNP0TUAyAbA6X/Xro2QduKOf4GkZgOgYrT7Td1DcZ+T6yz2sI6c77rwRBOZZRtV69pQ+YvRv5Z0Iw8Ia6KcMwDlQjSfBmY+vXObAZ37jx9vrUaEajmDqy/wCAcmId5bl5joKkCIZcjYLMsjbq3yJiVFfjzYpI5Ac+4Xj8SFQmX8yACvjejjVFBCDbtKwArNiJJxguYHaS6ITpHuiAA0lIlBO0fcAER4RKD5V4zVzZ+WDGcDPYEa+V9dTUiWX4uxYXgXKCMyrwmLOuUY9wj3JwztnRBjH/7VbQ==",
    algorithmVector ECDSAP256SHA256 28494
    "s4Oo5urFD+xIBNbyTS6mB3BOt0HA6lNfCQA3uyN7ZSryHsq0NF6G5ZchGZcvCXiIgwKyu+qHsIHIxHhexUhVJw=="
    "CUyZ5Bh3jXCzf0sGyR1UA16akxvWHDG/69KiSnVaTEfBceAKXWpsLSQhusghipe6k3mZSZgV0LwP5OmACDs76Q==",
    algorithmVector ECDSAP384SHA384 19660
    "ubIVTls/8QQA0kSIwEFrdc28mL2bfJCGcdUnQZt/AzuA4hUo2GFhTEE04YE+4vP2e9BUDtAeLqJfUBW38/evmABn8aZQCS7WiK4vX1eKhphqz1y2vcZ26c+sGY27tD1W"
    "my4e9sM05zGGEL8VTn1i34pXuQvyPr4QkFW5obPTjnmruW17svoS3Zg23fY/pRVEsteRZiGFZgNOevv0yNcJGoKAA5TuIL97ydpHB3TzsY3RYhryQ51rYlPGDW2u8RiQ",
    algorithmVector ED25519 65150
    "sx/72+69B2H7czI40TFPr5PQAJRT1RU5fgvxRbSS5XA="
    "Mu7NvqYYczsZWRwcT8JlNSrhXfL0gtzPECTTv2wxLcBec94w6m6Ac1hdP2C5KxKJ4GPLThL3UvWXiTQtUKUxDQ==",
    algorithmVector ED448 15893
    "3Tz1QwKZTN9DQ6qS3+C/juOZutFzydDDXqeveGWXBiLW8lHlvmuvmjnj+CCBVoZ9b82Z8drBeLwA"
    "/0WgnpXHg3Qllo5pDiDtZ9z0syz3Q9TdwFaFOf0T3zLbjHzvkteFwA/u4T8PLtubjiKG9VLY34IADuYXKJCAjeZiN/kVfQ9nc+Q7dFxWGNchybx5cIruJAKZV9m/KbEmMC4pqBLlWx/5UgB3y6b3ojYA"
  ]

supportedAlgorithms :: [AlgorithmType]
supportedAlgorithms = [RSASHA1, RSASHA1_NSEC3_SHA1, RSASHA256, RSASHA512, ECDSAP256SHA256, ECDSAP384SHA384, ED25519, ED448]

algorithmVector :: AlgorithmType -> Int -> String -> String -> SignatureVector
algorithmVector alg tag key sig =
  ( exampleName
  , [A (read "192.0.2.1")]
  , RRSIGData RT.A alg 2 3600 2000000000 1600000000 tag exampleName (parseBase64 sig)
  , DNSKEYData [ZoneKey] alg (parseBase64 key)
  )

testAlgorithmVector :: SignatureVector -> TestTree
testAlgorithmVector (owner, rrset, sig, key) = testCase (show (_keyAlgorithm key)) $ do
  algorithmFromMnemonic (mnemonic (_keyAlgorithm key)) @?= Just (_keyAlgorithm key)
  assertBool "valid signature" $ verifySignature owner rrset sig key
  mapM_ (\(label, sig', key') -> assertBool label $ not $ verifySignature owner rrset sig' key')
    [ ("empty key", sig, key { _publicKey = BS.empty })
    , ("truncated key", sig, key { _publicKey = BS.init (_publicKey key) })
    , ("empty signature", sig { _signature = BS.empty }, key)
    , ("truncated signature", sig { _signature = BS.init (_signature sig) }, key)
    , ("oversized signature", sig { _signature = _signature sig <> BS.singleton 0 }, key)
    , ("mismatched key algorithm", sig, key { _keyAlgorithm = DH })
    , ("missing zone key flag", sig, key { _flags = [] })
    , ("same public key with a different key tag", sig, key { _flags = [ZoneKey, SecureEntryPoint] })
    , ("changed signed data", sig { _originalTTL = 3601 }, key)
    ]
  where
    mnemonic RSASHA1 = "RSASHA1"
    mnemonic RSASHA1_NSEC3_SHA1 = "RSASHA1_NSEC3_SHA1"
    mnemonic RSASHA256 = "RSASHA256"
    mnemonic RSASHA512 = "RSASHA512"
    mnemonic ECDSAP256SHA256 = "ECDSAP256SHA256"
    mnemonic ECDSAP384SHA384 = "ECDSAP384SHA384"
    mnemonic ED25519 = "ED25519"
    mnemonic ED448 = "ED448"
    mnemonic _ = "unsupported"
