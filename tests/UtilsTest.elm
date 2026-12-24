module UtilsTest exposing (suite)

import Expect
import Test exposing (Test, describe, test)
import Utils


suite : Test
suite =
  describe
    "Utils"
    [ test "columnFileUrl uses the read-only ID" <|
        \_ -> Utils.columnFileUrl "abc123" "playlists" "cover_image" 7
          |> Expect.equal
              ("https://www.airsequel.com/readonly/abc123"
                ++ "/tables/playlists/columns/cover_image/files/rowid/7"
              )
    , test "fileContentUrl points to the files table's content column" <|
        \_ -> Utils.fileContentUrl "abc123" 42
          |> Expect.equal
              ("https://www.airsequel.com/readonly/abc123"
                ++ "/tables/files/columns/content/files/rowid/42"
              )
    , test "addStarIf" <|
        \_ -> ( Utils.addStarIf True, Utils.addStarIf False )
          |> Expect.equal ( "⭐️ ", "" )
    , test "signedInt" <|
        \_ -> List.map Utils.signedInt [ 2, 0, -3 ]
          |> Expect.equal [ "+2", "0", "−3" ]
    ]
