module Types.SongSettingsTest exposing (suite)

import Dict
import Expect
import Json.Decode as JD
import Test exposing (Test, describe, test)
import Types.SongSettings exposing (ColorScheme(..), SongSettings, dictDecoder, encodeDict)


settings : SongSettings
settings =
  { colorScheme = Sepia
  , showHeading = False
  , showPageNumbers = Nothing
  , pageMaxWidth = 812.5
  , centerPages = True
  , showDividers = False
  , metronomeBpm = Just 96
  , source = Just "file:7"
  , transposition = -3
  }


suite : Test
suite =
  describe
    "Types.SongSettings"
    [ test "round-trips through JSON" <|
        \_ ->
          let
            dict =
              Dict.fromList
                [ ( "h:1", settings )
                , ( "v:1", { settings | colorScheme = Dark, showPageNumbers = Just True, metronomeBpm = Nothing, source = Nothing } )
                , ( "v:2", { settings | colorScheme = Light } )
                ]
          in
          encodeDict dict
            |> JD.decodeValue dictDecoder
            |> Expect.equal (Ok dict)
    , test "decodes settings stored before the metronome, sources and transposition existed" <|
        \_ -> JD.decodeString
          dictDecoder
          """
          { "h:1":
            { "colorScheme": "dark"
            , "showHeading": true
            , "showPageNumbers": null
            , "pageMaxWidth": 900
            , "centerPages": false
            , "showDividers": true
            }
          }
          """
          |> Result.map (Dict.get "h:1" >> Maybe.map (\s -> ( ( s.colorScheme, s.metronomeBpm ), s.source, s.transposition )))
          |> Expect.equal (Ok (Just ( ( Dark, Nothing ), Nothing, 0 )))
    , test "falls back to the light scheme for unknown values" <|
        \_ -> JD.decodeString
          dictDecoder
          """
          { "x":
            { "colorScheme": "neon"
            , "showHeading": true
            , "showPageNumbers": true
            , "pageMaxWidth": 900
            , "centerPages": false
            , "showDividers": true
            , "metronomeBpm": null
            }
          }
          """
          |> Result.map (Dict.get "x" >> Maybe.map .colorScheme)
          |> Expect.equal (Ok (Just Light))
    ]
