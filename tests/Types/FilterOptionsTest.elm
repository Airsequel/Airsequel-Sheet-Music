module Types.FilterOptionsTest exposing (suite)

import Expect
import Json.Decode as JD
import Test exposing (Test, describe, test)
import Types.FilterOptions exposing (filterOptionsDecoder)


suite : Test
suite =
  describe
    "Types.FilterOptions.filterOptionsDecoder"
    [ test "groups values by field, sorted and deduplicated" <|
        \_ -> JD.decodeString
          filterOptionsDecoder
          """
          [ {"field": "interpreter", "value": "Zoe"}
          , {"field": "interpreter", "value": "Adam"}
          , {"field": "interpreter", "value": "Zoe"}
          , {"field": "key", "value": "D"}
          , {"field": "tempo", "value": "120"}
          , {"field": "unknown", "value": "ignored"}
          ]
          """
          |> Expect.equal
              (Ok
                  { interpreters = [ "Adam", "Zoe" ]
                  , instrumentations = []
                  , keys = [ "D" ]
                  , tempos = [ "120" ]
                  }
              )
    , test "splits comma-separated instrumentations" <|
        \_ -> JD.decodeString
          filterOptionsDecoder
          """
          [ {"field": "instrumentation", "value": "Piano, Voice"}
          , {"field": "instrumentation", "value": "Guitar,,Piano "}
          ]
          """
          |> Result.map .instrumentations
          |> Expect.equal (Ok [ "Guitar", "Piano", "Voice" ])
    ]
