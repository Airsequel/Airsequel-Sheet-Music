module Types.SheetSourceTest exposing (suite)

import Expect
import Test exposing (Test, describe, test)
import Types.File exposing (File)
import Types.SheetSource exposing (SheetSource(..), description, fromFiles, key, label, select)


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


page : Int -> String -> File
page rowid name =
  { rowid = rowid, name = Just name, filetype = Just "png" }


{-| Keys of the sources and the rowids of their images
-}
imageGroups : List String -> List ( String, List Int )
imageGroups names =
  fromFiles (List.indexedMap page names)
    |> List.map
        (\source -> case source of
          Images _ files ->
            ( key source, List.map .rowid files )
          _ ->
            ( key source, [] )
        )


selectKey : Maybe String -> List SheetSource -> Maybe SheetSource
selectKey sourceKey =
  select { sourceKey = sourceKey, preferredPart = Nothing }


{-| Key of the source selected for a song with a Bb and an Eb part
-}
selectPart : Maybe String -> Maybe String -> List File -> Maybe String
selectPart sourceKey preferredPart otherFiles =
  fromFiles (page 1 "Tune Bb" :: page 2 "Tune Eb" :: otherFiles)
    |> select { sourceKey = sourceKey, preferredPart = preferredPart }
    |> Maybe.map key


suite : Test
suite =
  describe
    "Types.SheetSource"
    [ describe
        "fromFiles"
        [ test "groups images and orders by preference" <|
            \_ -> fromFiles [ ly, png1, mp3, pdf, png2 ]
              |> Expect.equal [ LilyPond ly, Images Nothing [ png1, png2 ], Pdf pdf ]
        , test "lists every document separately" <|
            \_ -> fromFiles [ ly, file 6 "ly", pdf, file 7 "pdf" ]
              |> List.map key
              |> Expect.equal [ "file:3", "file:6", "file:4", "file:7" ]
        , test "has no sources without sheet files" <|
            \_ -> fromFiles [ mp3 ] |> Expect.equal []
        ]
    , describe
        "instrument parts"
        [ test "splits images by part and keeps their order" <|
            \_ -> imageGroups
              [ "Blues 1 Bb 1", "Blues 1 Bb 2", "Blues 1 Eb 1", "Blues 1 Eb 2" ]
              |> Expect.equal [ ( "images:Bb", [ 0, 1 ] ), ( "images:Eb", [ 2, 3 ] ) ]
        , test "supports names without page number" <|
            \_ -> imageGroups [ "Funky Bb", "Funky Bb", "Funky Eb" ]
              |> Expect.equal [ ( "images:Bb", [ 0, 1 ] ), ( "images:Eb", [ 2 ] ) ]
        , test "distinguishes clefs" <|
            \_ -> imageGroups
              [ "Tune – C", "Tune – C (Bass Clef)", "Tune — Bb Instruments" ]
              |> List.map Tuple.first
              |> Expect.equal [ "images:C", "images:C bass", "images:Bb" ]
        , test "does not split by a key in the title" <|
            \_ -> imageGroups [ "Shufflin' in F 01", "Shufflin' in F 02" ]
              |> Expect.equal [ ( "images", [ 0, 1 ] ) ]
        , test "does not split if a page has no part" <|
            \_ -> imageGroups [ "Tune Bb", "Tune Eb", "Tune Cover" ]
              |> Expect.equal [ ( "images", [ 0, 1, 2 ] ) ]
        , test "labels the source with the part" <|
            \_ -> fromFiles [ page 1 "Tune Bb", page 2 "Tune Eb" ]
              |> List.map (\source -> ( label source, description source ))
              |> Expect.equal
                  [ ( "Bb", "Bb part (1 page)" ), ( "Eb", "Eb part (1 page)" ) ]
        ]
    , describe
        "select"
        [ test "picks the source with the stored key" <|
            \_ -> selectKey (Just "images") (fromFiles [ png1, ly ])
              |> Expect.equal (Just (Images Nothing [ png1 ]))
        , test "falls back to the preferred source without a choice" <|
            \_ -> selectKey Nothing (fromFiles [ png1, ly ])
              |> Expect.equal (Just (LilyPond ly))
        , test "falls back to the preferred source for a removed file" <|
            \_ -> selectKey (Just "file:99") (fromFiles [ png1, pdf ])
              |> Expect.equal (Just (Images Nothing [ png1 ]))
        , test "shows the first part without any choice" <|
            \_ -> selectPart Nothing Nothing []
              |> Expect.equal (Just "images:Bb")
        , test "shows the part last chosen in another song" <|
            \_ -> selectPart Nothing (Just "Eb") []
              |> Expect.equal (Just "images:Eb")
        , test "prefers the last chosen part over an earlier choice" <|
            \_ -> selectPart (Just "images:Bb") (Just "Eb") []
              |> Expect.equal (Just "images:Eb")
        , test "keeps the song's choice if it lacks the last chosen part" <|
            \_ -> selectPart (Just "images:Eb") (Just "F") []
              |> Expect.equal (Just "images:Eb")
        , test "does not replace a LilyPond file by the last chosen part" <|
            \_ -> selectPart Nothing (Just "Eb") [ ly ]
              |> Expect.equal (Just "file:3")
        , test "does not replace a chosen PDF by the last chosen part" <|
            \_ -> selectPart (Just "file:4") (Just "Eb") [ pdf ]
              |> Expect.equal (Just "file:4")
        , test "is Nothing without sources" <|
            \_ -> selectKey (Just "images") [] |> Expect.equal Nothing
        ]
    , test "description names the file" <|
        \_ -> List.map description (fromFiles [ png1, ly ])
          |> Expect.equal [ "LilyPond: File 3", "Images (1 page)" ]
    ]
