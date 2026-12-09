module Types.PlaylistTest exposing (suite)

import Expect
import Json.Decode as JD
import Test exposing (Test, describe, test)
import Types.Playlist exposing (playlistsDecoder)


suite : Test
suite =
  describe
    "Types.Playlist.playlistsDecoder"
    [ test "decodes song IDs stored as JSON text, with embedded newlines" <|
        \_ -> JD.decodeString
          playlistsDecoder
          """
          [ { "rowid": 1
            , "name": "Gig"
            , "songs": "[3,\\n 1, 2]"
            , "cover_image": "{\\"url\\":\\"https://example.com\\"}"
            }
          ]
          """
          |> Expect.equal
              (Ok
                  [ { rowid = 1
                  , name = "Gig"
                  , songIds = [ 3, 1, 2 ]
                  , hasCoverImage = True
                  }
                  ]
              )
    , test "falls back to defaults for null name, malformed songs, no cover" <|
        \_ -> JD.decodeString
          playlistsDecoder
          """
          [ {"rowid": 2, "name": null, "songs": "[1,", "cover_image": null} ]
          """
          |> Expect.equal
              (Ok
                  [ { rowid = 2
                  , name = ""
                  , songIds = []
                  , hasCoverImage = False
                  }
                  ]
              )
    ]
