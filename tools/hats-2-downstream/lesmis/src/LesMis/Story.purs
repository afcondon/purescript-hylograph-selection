-- | Who appears with whom in Les Misérables: 77 characters, 254 meetings
-- | (Knuth's co-occurrence data, in the shape d3's examples carry it).
module LesMis.Story
  ( Story
  , Character
  , Meeting
  , load
  ) where

import Prelude

import Affjax.ResponseFormat as ResponseFormat
import Affjax.Web as Affjax
import Data.Argonaut.Core as Json
import Data.Array as Array
import Data.Bifunctor (lmap)
import Data.Either (Either(..), note)
import Data.Int as Int
import Data.Map as Map
import Data.Maybe (fromMaybe)
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import Effect.Aff (Aff)
import Foreign.Object as Object
import Hylograph.Graph.JSON.Diagnostics (decodeGraphChecked, printCheckFailure)

-- | A character: its place in the file, its name, and the group the file
-- | puts it in.
type Character = { index :: Int, name :: String, group :: Int }

-- | Two characters who share scenes, and how many.
type Meeting = { source :: Int, target :: Int, scenes :: Number }

type Story = { characters :: Array Character, meetings :: Array Meeting }

load :: String -> Aff (Either String Story)
load url = Affjax.get ResponseFormat.json url <#> case _ of
  Left problem -> Left (Affjax.printError problem)
  Right response -> lmap (\problem -> url <> ": " <> problem) (decode response.body)

decode :: Json.Json -> Either String Story
decode json = do
  graph <- lmap printCheckFailure (decodeGraphChecked json)
  let
    characters = graph.nodes # Array.mapWithIndex \index node ->
      { index
      , name: node.id
      , group: fromMaybe 0 (Object.lookup "group" node.attributes >>= Json.toNumber <#> Int.round)
      }
    indexOf = Map.fromFoldable (characters <#> \character -> Tuple character.name character.index)
    place name = note ("no character named " <> name) (Map.lookup name indexOf)
  meetings <- graph.links # traverse \link -> ado
    source <- place link.source
    target <- place link.target
    in { source, target, scenes: link.weight }
  pure { characters, meetings }
