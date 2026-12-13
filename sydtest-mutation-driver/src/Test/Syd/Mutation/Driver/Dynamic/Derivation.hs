{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Just enough of Nix's derivations to add them to the store from inside a
-- build, with @nix derivation add@, under the @recursive-nix@ feature.
--
-- Every derivation made here has a single output, @out@, which is
-- content-addressed, so its path is only known once it is built.  Whatever
-- refers to it before then uses its placeholder, which Nix replaces with the
-- path when it builds the referring derivation.
module Test.Syd.Mutation.Driver.Dynamic.Derivation
  ( StorePath (..),
    parseStorePath,
    storePathsIn,
    storePathFile,
    Derivation (..),
    OutputMethod (..),
    derivationJSON,
    sanitiseDerivationName,
    outputPlaceholder,
    caOutputPlaceholder,
    shortHash,
    nixBase32,
    addDerivation,
  )
where

import qualified Crypto.Hash.SHA256 as SHA256
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import qualified Data.ByteString as SB
import qualified Data.ByteString.Lazy as LB
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.Environment (getEnvironment)
import System.Exit (die)
import System.Process.Typed (byteStringInput, proc, readProcessStdout_, setEnv, setStdin)

-- | A store path, by its name in the store directory: @<hash>-<name>@.
newtype StorePath = StorePath {unStorePath :: Text}
  deriving (Show, Eq, Ord)

storeDir :: Text
storeDir = "/nix/store/"

-- | The store path that a path is in, or is.
parseStorePath :: Text -> Maybe StorePath
parseStorePath path = do
  rest <- T.stripPrefix storeDir path
  let base = T.takeWhile (/= '/') rest
  let (hashPart, name) = T.splitAt 32 base
  if T.length hashPart == 32 && T.length name > 1 && T.isPrefixOf "-" name
    then Just (StorePath base)
    else Nothing

-- | Every store path named in a search-path-like value, such as @PATH@.
storePathsIn :: Text -> Set StorePath
storePathsIn value =
  Set.fromList [p | piece <- T.splitOn ":" value, Just p <- [parseStorePath piece]]

storePathFile :: StorePath -> FilePath
storePathFile (StorePath base) = concat [T.unpack storeDir, T.unpack base]

storePathHashPart :: StorePath -> Text
storePathHashPart (StorePath base) = T.take 32 base

storePathName :: StorePath -> Text
storePathName (StorePath base) = T.drop 33 base

-- | How a derivation's output is addressed by its contents.
data OutputMethod
  = -- | The output's serialisation, the way any content-addressed output is.
    OutputNar
  | -- | A single file without references to itself, which is how a
    -- derivation that produces a derivation must address it.
    OutputText
  deriving (Show, Eq)

-- | A derivation with a single content-addressed output, @out@.
--
-- Its environment gets @out@ set to the output's placeholder, which Nix
-- replaces with the output's path when it builds this.
data Derivation = Derivation
  { derivationName :: !Text,
    derivationSystem :: !Text,
    derivationBuilder :: !Text,
    derivationArgs :: ![Text],
    derivationEnv :: !(Map.Map Text Text),
    -- | Derivations whose @out@ this one reads.
    derivationInputDrvs :: !(Set StorePath),
    -- | Store paths this one reads that are not built by one of those.
    derivationInputSrcs :: !(Set StorePath),
    derivationOutputMethod :: !OutputMethod
  }
  deriving (Show, Eq)

-- | The JSON that @nix derivation add@ reads, in version 4 of Nix's format.
derivationJSON :: Derivation -> Aeson.Value
derivationJSON d =
  Aeson.object
    [ "name" Aeson..= derivationName d,
      "system" Aeson..= derivationSystem d,
      "builder" Aeson..= derivationBuilder d,
      "args" Aeson..= derivationArgs d,
      "env" Aeson..= Map.insert "out" (outputPlaceholder "out") (derivationEnv d),
      "inputs"
        Aeson..= Aeson.object
          [ "drvs"
              Aeson..= Aeson.object
                [ Key.fromText (unStorePath drv)
                    Aeson..= Aeson.object
                      [ "outputs" Aeson..= ["out" :: Text],
                        "dynamicOutputs" Aeson..= Aeson.object []
                      ]
                | drv <- Set.toAscList (derivationInputDrvs d)
                ],
            "srcs" Aeson..= map unStorePath (Set.toAscList (derivationInputSrcs d))
          ],
      "outputs"
        Aeson..= Aeson.object
          [ "out"
              Aeson..= Aeson.object
                [ "method" Aeson..= methodName (derivationOutputMethod d),
                  "hashAlgo" Aeson..= ("sha256" :: Text)
                ]
          ],
      "version" Aeson..= (4 :: Int)
    ]
  where
    methodName :: OutputMethod -> Text
    methodName = \case
      OutputNar -> "nar"
      OutputText -> "text"

-- | A derivation name that Nix accepts, made from any text: characters a
-- store path name may not hold become @_@, and it is cut short enough to
-- leave room for a @.drv@ suffix or two.
sanitiseDerivationName :: Text -> Text
sanitiseDerivationName = T.take 200 . T.map (\c -> if allowed c then c else '_')
  where
    allowed :: Char -> Bool
    allowed c =
      isAsciiLower c
        || isAsciiUpper c
        || isDigit c
        || c `elem` ("+-._?=" :: String)

-- | What a derivation's own output is called in its environment before it is
-- built: what @builtins.placeholder@ gives.
outputPlaceholder :: Text -> Text
outputPlaceholder outputName = placeholderOf (concat ["nix-output:", T.unpack outputName])

-- | What another derivation's content-addressed output is called before it
-- is built: what @builtins.outputOf@ gives for an existing derivation.
caOutputPlaceholder :: StorePath -> Text -> Text
caOutputPlaceholder drvPath outputName =
  let drvName = T.unpack (T.dropEnd 4 (storePathName drvPath))
      outputPathName = if outputName == "out" then drvName else concat [drvName, "-", T.unpack outputName]
   in placeholderOf (concat ["nix-upstream-output:", T.unpack (storePathHashPart drvPath), ":", outputPathName])

placeholderOf :: String -> Text
placeholderOf clearText = T.pack (concat ["/", T.unpack (nixBase32 (SHA256.hash (TE.encodeUtf8 (T.pack clearText))))])

-- | A few characters that tell texts apart, for naming derivations after
-- texts that are too long or have characters a name may not hold.
shortHash :: Text -> Text
shortHash = T.take 12 . nixBase32 . SHA256.hash . TE.encodeUtf8

-- | Nix's own base-32 encoding of hashes, which reads the bytes from the end.
nixBase32 :: SB.ByteString -> Text
nixBase32 bytes =
  let len = SB.length bytes
      chars = "0123456789abcdfghijklmnpqrsvwxyz" :: String
      byteAt :: Int -> Int
      byteAt i = if i < len then fromIntegral (SB.index bytes i) else 0
      charAt :: Int -> Char
      charAt n =
        let b = n * 5
            i = b `div` 8
            j = b `mod` 8
            c = (byteAt i `shiftR` j) .|. (byteAt (i + 1) `shiftL` (8 - j))
         in case drop (c .&. 0x1f) chars of
              d : _ -> d
              [] -> '0'
      encodedLength = if len == 0 then 0 else (len * 8 - 1) `div` 5 + 1
   in T.pack [charAt n | n <- [encodedLength - 1, encodedLength - 2 .. 0]]

-- | Add a derivation to the store, with the given @nix@ executable, and
-- return where it is.
addDerivation :: FilePath -> Derivation -> IO StorePath
addDerivation nix derivation = do
  environment <- getEnvironment
  let config = "extra-experimental-features = nix-command ca-derivations dynamic-derivations"
  output <-
    readProcessStdout_ $
      setEnv (("NIX_CONFIG", config) : filter ((/= "NIX_CONFIG") . fst) environment) $
        setStdin (byteStringInput (Aeson.encode (derivationJSON derivation))) $
          proc nix ["derivation", "add"]
  let printed = T.strip (TE.decodeUtf8Lenient (LB.toStrict output))
  case parseStorePath printed of
    Just drvPath -> pure drvPath
    Nothing ->
      die $
        unwords
          [ "nix derivation add printed",
            show printed,
            "instead of the path of",
            T.unpack (derivationName derivation)
          ]
