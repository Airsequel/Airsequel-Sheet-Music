module Types.SheetSource exposing
  ( SheetSource(..)
  , description
  , fromFiles
  , instrumentPart
  , key
  , label
  , select
  )

import Types.File exposing (File)


{-| Something the play views can show for a song: its image pages
(all of them, or the ones of the named instrument part, e.g. "Bb"),
or one document rendered page by page with pdf.js (a PDF, or a LilyPond
file, which is engraved to PDF in the browser first).

A song can have several, e.g. a scan and a LilyPond transcription of it.
-}
type SheetSource
  = Images (Maybe String) (List File)
  | Pdf File
  | LilyPond File


{-| All sources of a song in order of preference: LilyPond files first
(engraved cleanly at any size), then image pages, then PDFs.
Image pages of several instrument parts are one source per part.
-}
fromFiles : List File -> List SheetSource
fromFiles files =
  List.map LilyPond (List.filter Types.File.isLilyPond files)
  ++ imageSources (List.filter Types.File.isImage files)
  ++ List.map Pdf (List.filter Types.File.isPdf files)


{-| Images are only split if all of them name a part and there are
at least two different ones. Otherwise the supposed part could be
the end of the title (e.g. "Concerto in Bb"), or pages would get lost.
-}
imageSources : List File -> List SheetSource
imageSources images =
  let
    parts =
      List.filterMap (.name >> Maybe.andThen partFromName) images
  in
  if List.length parts < List.length images
    then [ Images Nothing images ]
    else case unique parts of
      [] ->
        []
      [_] ->
        [ Images Nothing images ]
      uniqueParts ->
        List.map
          (\part -> Images
              (Just part)
              (List.filter
                  (\image -> Maybe.andThen partFromName image.name == Just part)
                  images
              )
          )
          uniqueParts


{-| Remove duplicates, keeping the order of the first occurrences
-}
unique : List String -> List String
unique =
  List.foldl
    (\item acc ->
        if List.member item acc
          then acc
          else acc ++ [ item ]
    )
    []


{-| The instrument part at the end of a page's name, before its optional
page number: the transposition of the instruments and optionally their clef,
e.g. "Blues 1 Bb 2" -> "Bb", "Doxy C (Bass Clef)" -> "C bass"
-}
partFromName : String -> Maybe String
partFromName name =
  let
    transposition reversedWords =
      case reversedWords of
        "Instruments" :: rest ->
          transposition rest
        word :: _ ->
          if List.member word [ "C", "Bb", "Eb", "F" ]
            then Just word
            else Nothing
        [] ->
          Nothing

    withClef reversedWords =
      case reversedWords of
        clefWord :: clef :: rest ->
          if String.toLower clefWord == "clef"
            then transposition rest
              |> Maybe.map (\part -> part ++ " " ++ String.toLower clef)
            else transposition reversedWords
        _ ->
          transposition reversedWords

    withPageNumber reversedWords =
      case reversedWords of
        word :: rest ->
          if String.all Char.isDigit word
            then withClef rest
            else withClef reversedWords
        [] ->
          Nothing
  in
  name
    |> String.filter (\char -> char /= '(' && char /= ')')
    |> String.words
    |> List.reverse
    |> withPageNumber


{-| Identifies a source of a song, so that the choice can be stored
in the song settings
-}
key : SheetSource -> String
key source =
  case source of
    Images Nothing _ ->
      "images"
    Images (Just part )_ ->
      "images:" ++ part
    Pdf file ->
      "file:" ++ String.fromInt file.rowid
    LilyPond file ->
      "file:" ++ String.fromInt file.rowid


{-| Short label for the source buttons of the play views
-}
label : SheetSource -> String
label source =
  case source of
    Images part _ ->
      Maybe.withDefault "IMG" part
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
    Images part files ->
      (case part of
          Just partName ->
            partName ++ " part ("
          Nothing ->
            "Images ("
      )
      ++ String.fromInt (List.length files)
      ++ (if List.length files == 1
          then " page)"
          else " pages)"
      )
    Pdf file ->
      withName "PDF" file
    LilyPond file ->
      withName "LilyPond" file


{-| The instrument part a source shows, if the song has several
-}
instrumentPart : SheetSource -> Maybe String
instrumentPart source =
  case source of
    Images part _ ->
      part
    _ ->
      Nothing


{-| The source with the key chosen for the song, or the first one if there
is none (no choice made yet, or the chosen file was removed from the song).

If that is an instrument part, the part last chosen in any song takes
precedence, provided that the song has it. It never replaces other kinds
of sources, e.g. a LilyPond file.
-}
select :
  { sourceKey : Maybe String, preferredPart : Maybe String }
  -> List SheetSource
  -> Maybe SheetSource
select { sourceKey, preferredPart } sources =
  let
    firstWith : (SheetSource -> Bool) -> Maybe SheetSource
    firstWith predicate =
      List.filter predicate sources
        |> List.head

    orElse : Maybe a -> Maybe a -> Maybe a
    orElse fallback value =
      if value == Nothing
        then fallback
        else value

    ofSong =
      firstWith (\source -> Just (key source) == sourceKey)
        |> orElse (List.head sources)
  in
  if preferredPart /= Nothing && Maybe.andThen instrumentPart ofSong /= Nothing
    then firstWith (\source -> instrumentPart source == preferredPart)
      |> orElse ofSong
    else ofSong
