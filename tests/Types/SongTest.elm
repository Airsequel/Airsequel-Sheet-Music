module Types.SongTest exposing (suite)

import Expect
import Json.Decode as JD
import Test exposing (Test, describe, test)
import Types.Song exposing (Song, songDecoder, songsPageDecoder, tempoBpm)


minimalSongJson : String
minimalSongJson =
  """
  { "rowid": 5
  , "name": "Clair de Lune"
  , "instrumentation": "Piano"
  , "tempo": "Andante 66-72"
  , "key": null
  , "interpreter": null
  , "numberOfFiles": "2"
  , "filetypes": "png"
  , "is_favorite": true
  , "total_count": "17"
  }
  """


songWithTempo : Maybe String -> Result JD.Error Song
songWithTempo tempo =
  JD.decodeString (songDecoder False) minimalSongJson
    |> Result.map (\song -> { song | tempo = tempo })


suite : Test
suite =
  describe
    "Types.Song"
    [ describe
        "songDecoder"
        [ test "decodes a song without the optional fields" <|
            \_ -> JD.decodeString (songDecoder False) minimalSongJson
              |> Expect.equal
                  (Ok
                      { rowid = 5
                      , name = "Clair de Lune"
                      , instrumentation = Just "Piano"
                      , style = Nothing
                      , tempo = Just "Andante 66-72"
                      , key = Nothing
                      , interpreter = Nothing
                      , composer = Nothing
                      , arranger = Nothing
                      , description = Nothing
                      , numberOfFiles = 2
                      , filetypes = Just "png"
                      , files = []
                      , isFavorite = True
                      }
                  )
        , test "decodes the files JSON string when requested" <|
            \_ -> JD.decodeString
              (songDecoder True)
              (String.replace
                  "\"rowid\": 5"
                  "\"rowid\": 5, \"files\": \"[{\\\"rowid\\\": 9, \\\"filetype\\\": \\\"pdf\\\"}]\""
                  minimalSongJson
              )
              |> Result.map .files
              |> Expect.equal (Ok [ { rowid = 9, name = Nothing, filetype = Just "pdf" } ])
        , test "fails on malformed files JSON" <|
            \_ -> JD.decodeString
              (songDecoder True)
              (String.replace "\"rowid\": 5" "\"rowid\": 5, \"files\": \"[\"" minimalSongJson)
              |> Expect.err
        , test "treats an unparsable numberOfFiles as 0" <|
            \_ -> JD.decodeString
              (songDecoder False)
              (String.replace "\"2\"" "\"many\"" minimalSongJson)
              |> Result.map .numberOfFiles
              |> Expect.equal (Ok 0)
        ]
    , describe
        "songsPageDecoder"
        [ test "reads the total count from the first row" <|
            \_ -> JD.decodeString
              songsPageDecoder
              ("[" ++ minimalSongJson ++ "," ++ minimalSongJson ++ "]")
              |> Result.map (\page -> ( List.length page.songs, page.totalCount ))
              |> Expect.equal (Ok ( 2, 17 ))
        , test "has a total count of 0 when empty" <|
            \_ -> JD.decodeString songsPageDecoder "[]"
              |> Expect.equal (Ok { songs = [], totalCount = 0 })
        ]
    , describe
        "tempoBpm"
        (List.map
            (\( tempo, expected ) -> test (Debug.toString tempo) <|
                \_ -> songWithTempo tempo
                  |> Result.map tempoBpm
                  |> Expect.equal (Ok expected)
            )
            [ ( Just "120", Just 120 )
            , ( Just "120-130 bpm", Just 120 )
            , ( Just "Andante 66-72", Just 66 )
            , ( Just "♩= 90", Just 90 )
            , ( Just "Allegro", Nothing )
            , ( Just "", Nothing )
            , ( Nothing, Nothing )
            ]
        )
    ]
