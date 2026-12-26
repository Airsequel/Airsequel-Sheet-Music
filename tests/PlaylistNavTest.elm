module PlaylistNavTest exposing (suite)

import Dict
import Expect
import PlaylistNav
import Test exposing (Test, describe, test)


neighbors : List Int -> String -> String -> Maybe ( Maybe Int, Maybe Int )
neighbors songIds playlistId songId =
  PlaylistNav.playlistNav
    (Ok
        { data = Just
            { root =
                [ { rowid = 3
                  , name = "Gig"
                  , songIds = songIds
                  , hasCoverImage = False
                  }
                ]
            }
        , errors = Nothing
        }
    )
    (Dict.fromList [ ( "playlist", playlistId ) ])
    songId
    |> Maybe.map (\nav -> ( nav.previous, nav.next ))


suite : Test
suite =
  describe
    "PlaylistNav"
    [ test "follows the order of the playlist" <|
        \_ -> neighbors [ 9, 2, 5 ] "3" "2"
          |> Expect.equal (Just ( Just 9, Just 5 ))
    , test "has no previous song at the start" <|
        \_ -> neighbors [ 9, 2, 5 ] "3" "9"
          |> Expect.equal (Just ( Nothing, Just 2 ))
    , test "has no next song at the end" <|
        \_ -> neighbors [ 9, 2, 5 ] "3" "5"
          |> Expect.equal (Just ( Just 2, Nothing ))
    , test "does not loop if a song is included several times" <|
        \_ -> neighbors [ 9, 2, 9, 5 ] "3" "2"
          |> Expect.equal (Just ( Just 9, Just 5 ))
    , test "is Nothing for songs that are not in the playlist" <|
        \_ -> neighbors [ 9, 2, 5 ] "3" "7"
          |> Expect.equal Nothing
    , test "is Nothing for unknown playlists" <|
        \_ -> neighbors [ 9, 2, 5 ] "4" "2"
          |> Expect.equal Nothing
    , test "is Nothing without a playlist in the URL" <|
        \_ -> PlaylistNav.playlistNav
          (Ok { data = Nothing, errors = Nothing })
          Dict.empty
          "2"
          |> Expect.equal Nothing
    , test "generates the query string" <|
        \_ -> PlaylistNav.toQuery (Just 3)
          |> Expect.equal "?playlist=3"
    ]
