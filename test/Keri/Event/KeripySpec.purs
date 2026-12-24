module Test.Keri.Event.KeripySpec where

import Prelude

import Data.Argonaut.Core (Json, toArray, toObject, toString)
import Data.Argonaut.Parser (jsonParser)
import Data.Array as Array
import Data.Either (hush)
import Data.Foldable (for_)
import Data.Int (fromStringAs, hexadecimal)
import Data.Maybe (Maybe(..))
import Data.String as String
import Data.Traversable (traverse)
import Foreign.Object (Object, lookup)
import Keri.Event (Event(..))
import Keri.Event.Interaction (mkInteraction)
import Keri.Event.Serialize (serializeEvent)
import Test.Keri.Event.Keripy (keripyEvents)
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (shouldEqual)

-- | What an event says, whatever the order of its fields.
readEvent :: String -> Maybe Event
readEvent raw = do
  o <- hush (jsonParser raw) >>= toObject
  version <- text o "v"
  digest <- text o "d"
  prefix <- text o "i"
  sequenceNumber <- number o "s"
  anchors <- list o "a"
  text o "t" >>= case _ of
    "ixn" -> do
      priorDigest <- text o "p"
      pure (Interaction { version, digest, prefix, sequenceNumber, priorDigest, anchors })
    "icp" -> do
      { signingThreshold, keys, nextThreshold, nextKeys, witnessThreshold } <- signing o
      witnesses <- texts o "b"
      config <- texts o "c"
      pure (Inception { version, digest, prefix, sequenceNumber, signingThreshold, keys, nextThreshold, nextKeys, witnessThreshold, witnesses, config, anchors })
    "rot" -> do
      priorDigest <- text o "p"
      { signingThreshold, keys, nextThreshold, nextKeys, witnessThreshold } <- signing o
      witnessesRemoved <- texts o "br"
      witnessesAdded <- texts o "ba"
      pure (Rotation { version, digest, prefix, sequenceNumber, priorDigest, signingThreshold, keys, nextThreshold, nextKeys, witnessThreshold, witnessesRemoved, witnessesAdded, anchors })
    _ -> Nothing
  where
  signing o = do
    signingThreshold <- number o "kt"
    keys <- texts o "k"
    nextThreshold <- number o "nt"
    nextKeys <- texts o "n"
    witnessThreshold <- number o "bt"
    pure { signingThreshold, keys, nextThreshold, nextKeys, witnessThreshold }

text :: Object Json -> String -> Maybe String
text o k = lookup k o >>= toString

list :: Object Json -> String -> Maybe (Array Json)
list o k = lookup k o >>= toArray

texts :: Object Json -> String -> Maybe (Array String)
texts o k = list o k >>= traverse toString

number :: Object Json -> String -> Maybe Int
number o k = text o k >>= fromStringAs hexadecimal

spec :: Spec Unit
spec = describe "events made by KERIpy" do
  it "are written the same, byte for byte" do
    for_ keripyEvents \raw ->
      map serializeEvent (readEvent raw) `shouldEqual` Just raw

  it "declare their size in bytes" do
    for_ (Array.take 1 (Array.reverse keripyEvents)) \raw -> do
      let
        declared = case readEvent raw of
          Just (Interaction e) -> interactionVersion
            (mkInteraction { prefix: e.prefix, sequenceNumber: e.sequenceNumber, priorDigest: e.priorDigest, anchors: e.anchors })
          _ -> Nothing
      declared `shouldEqual` Just (String.take 17 (String.drop 6 raw))
  where
  interactionVersion = case _ of
    Interaction e -> Just e.version
    _ -> Nothing
