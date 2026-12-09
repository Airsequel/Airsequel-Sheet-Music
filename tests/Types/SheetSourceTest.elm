module Types.SheetSourceTest exposing (suite)

import Expect
import Test exposing (Test, describe, test)
import Types.File exposing (File)
import Types.SheetSource exposing (SheetSource(..), description, fromFiles, key, select)


file : Int -> String -> File
file rowid filetype =
  { rowid = rowid, name = Just ("File " ++ String.fromInt rowid), filetype = Just filetype }


png1 : File
png1 =
  file 1 "png"


png2 : File
png2 =
  file 2 "PNG"


ly : File
ly =
  file 3 "ly"


pdf : File
pdf =
  file 4 "pdf"


mp3 : File
mp3 =
  file 5 "mp3"


suite : Test
suite =
  describe
    "Types.SheetSource"
    [ describe
        "fromFiles"
        [ test "groups images and orders by preference" <|
            \_ -> fromFiles [ ly, png1, mp3, pdf, png2 ]
              |> Expect.equal [ LilyPond ly, Images [ png1, png2 ], Pdf pdf ]
        , test "lists every document separately" <|
            \_ -> fromFiles [ ly, file 6 "ly", pdf, file 7 "pdf" ]
              |> List.map key
              |> Expect.equal [ "file:3", "file:6", "file:4", "file:7" ]
        , test "has no sources without sheet files" <|
            \_ -> fromFiles [ mp3 ] |> Expect.equal []
        ]
    , describe
        "select"
        [ test "picks the source with the stored key" <|
            \_ -> select (Just "images") (fromFiles [ png1, ly ])
              |> Expect.equal (Just (Images [ png1 ]))
        , test "falls back to the preferred source without a choice" <|
            \_ -> select Nothing (fromFiles [ png1, ly ])
              |> Expect.equal (Just (LilyPond ly))
        , test "falls back to the preferred source for a removed file" <|
            \_ -> select (Just "file:99") (fromFiles [ png1, pdf ])
              |> Expect.equal (Just (Images [ png1 ]))
        , test "is Nothing without sources" <|
            \_ -> select (Just "images") [] |> Expect.equal Nothing
        ]
    , test "description names the file" <|
        \_ -> List.map description (fromFiles [ png1, ly ])
          |> Expect.equal [ "LilyPond: File 3", "Images (1 page)" ]
    ]
