module Types.SheetSource exposing
  ( SheetSource(..)
  , description
  , fromFiles
  , key
  , label
  , select
  )

import Types.File exposing (File)


{-| Something the play views can show for a song: its image pages,
or one document rendered page by page with pdf.js (a PDF, or a LilyPond
file, which is engraved to PDF in the browser first).

A song can have several, e.g. a scan and a LilyPond transcription of it.
-}
type SheetSource
  = Images (List File)
  | Pdf File
  | LilyPond File


{-| All sources of a song in order of preference: LilyPond files first
(engraved cleanly at any size), then image pages, then PDFs.
-}
fromFiles : List File -> List SheetSource
fromFiles files =
  let
    images =
      List.filter Types.File.isImage files
  in
  List.map LilyPond (List.filter Types.File.isLilyPond files)
  ++ (if List.isEmpty images
      then []
      else [ Images images ]
  )
  ++ List.map Pdf (List.filter Types.File.isPdf files)


{-| Identifies a source of a song, so that the choice can be stored
in the song settings
-}
key : SheetSource -> String
key source =
  case source of
    Images _ ->
      "images"
    Pdf file ->
      "file:" ++ String.fromInt file.rowid
    LilyPond file ->
      "file:" ++ String.fromInt file.rowid


{-| Short label for the source buttons of the play views
-}
label : SheetSource -> String
label source =
  case source of
    Images _ ->
      "IMG"
    Pdf _ ->
      "PDF"
    LilyPond _ ->
      "LY"


description : SheetSource -> String
description source =
  let
    withName kind file =
      case file.name of
        Just name ->
          if String.trim name == ""
            then kind
            else kind ++ ": " ++ name
        Nothing ->
          kind
  in
  case source of
    Images files ->
      "Images ("
      ++ String.fromInt (List.length files)
      ++ (if List.length files == 1
          then " page)"
          else " pages)"
      )
    Pdf file ->
      withName "PDF" file
    LilyPond file ->
      withName "LilyPond" file


{-| The source with the given key, or the preferred one if there is none
(no choice made yet, or the chosen file was removed from the song)
-}
select : Maybe String -> List SheetSource -> Maybe SheetSource
select wanted sources =
  let
    chosen =
      case wanted of
        Just wantedKey ->
          sources
            |> List.filter (\source -> key source == wantedKey)
            |> List.head
        Nothing ->
          Nothing
  in
  case chosen of
    Just source ->
      Just source
    Nothing ->
      List.head sources
