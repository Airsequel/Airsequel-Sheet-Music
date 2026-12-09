module Types.FileTest exposing (suite)

import Expect
import Json.Decode as JD
import Test exposing (Test, describe, test)
import Types.File exposing (File, fileDecoder, isAudio, isImage, isLilyPond, isPdf)


withType : Maybe String -> File
withType filetype =
  { rowid = 1, name = Nothing, filetype = filetype }


suite : Test
suite =
  describe
    "Types.File"
    [ describe
        "fileDecoder"
        [ test "decodes a complete file" <|
            \_ -> JD.decodeString
              fileDecoder
              """{"rowid": 3, "name": "Page 1", "filetype": "png"}"""
              |> Expect.equal
                  (Ok { rowid = 3, name = Just "Page 1", filetype = Just "png" })
        , test "allows a missing name and a null filetype" <|
            \_ -> JD.decodeString fileDecoder """{"rowid": 3, "filetype": null}"""
              |> Expect.equal (Ok { rowid = 3, name = Nothing, filetype = Nothing })
        , test "requires the filetype field" <|
            \_ -> JD.decodeString fileDecoder """{"rowid": 3}"""
              |> Expect.err
        ]
    , describe
        "classification is case-insensitive"
        [ test "isAudio" <|
            \_ -> List.map (withType >> isAudio) [ Just "MP3", Just "flac", Just "png", Nothing ]
              |> Expect.equal [ True, True, False, False ]
        , test "isImage" <|
            \_ -> List.map (withType >> isImage) [ Just "PNG", Just "jpeg", Just "pdf", Nothing ]
              |> Expect.equal [ True, True, False, False ]
        , test "isPdf" <|
            \_ -> List.map (withType >> isPdf) [ Just "PDF", Just "pdf", Just "png", Nothing ]
              |> Expect.equal [ True, True, False, False ]
        , test "isLilyPond" <|
            \_ -> List.map (withType >> isLilyPond) [ Just "LY", Just "ly", Just "pdf", Nothing ]
              |> Expect.equal [ True, True, False, False ]
        ]
    ]
