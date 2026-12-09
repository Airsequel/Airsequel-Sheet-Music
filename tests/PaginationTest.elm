module PaginationTest exposing (suite)

import Expect
import Fuzz
import Pagination exposing (paginationWindow)
import Test exposing (Test, describe, fuzz2, test)


suite : Test
suite =
  describe
    "Pagination.paginationWindow"
    [ test "shows all pages when there are few" <|
        \_ -> paginationWindow 2 4
          |> Expect.equal [ Just 1, Just 2, Just 3, Just 4 ]
    , test "on the first page" <|
        \_ -> paginationWindow 1 10
          |> Expect.equal [ Just 1, Just 2, Just 3, Nothing, Just 10 ]
    , test "in the middle" <|
        \_ -> paginationWindow 5 10
          |> Expect.equal
              [ Just 1, Nothing, Just 4, Just 5, Just 6, Nothing, Just 10 ]
    , test "on the last page" <|
        \_ -> paginationWindow 10 10
          |> Expect.equal [ Just 1, Nothing, Just 8, Just 9, Just 10 ]
    , test "two pages" <|
        \_ -> paginationWindow 2 2
          |> Expect.equal [ Just 1, Just 2 ]
    , fuzz2
        (Fuzz.intRange 2 500)
        (Fuzz.intRange 1 500)
        "always contains first, current, and last page, strictly ascending"
        (\total currentRaw ->
            let
              current =
                Basics.min currentRaw total

              pages =
                paginationWindow current total
                  |> List.filterMap identity
            in
            Expect.all
              [ \ps -> List.head ps |> Expect.equal (Just 1)
              , \ps -> List.reverse ps |> List.head |> Expect.equal (Just total)
              , \ps -> List.member current ps |> Expect.equal True
              , \ps -> List.map2 (<) ps (List.drop 1 ps)
                |> List.all identity
                |> Expect.equal True
              ]
              pages
        )
    , fuzz2
        (Fuzz.intRange 2 500)
        (Fuzz.intRange 1 500)
        "places an ellipsis exactly where pages are skipped"
        (\total currentRaw ->
            let
              items =
                paginationWindow (Basics.min currentRaw total) total

              isValid prev rest =
                case rest of
                  Nothing :: (Just next) :: more ->
                    next - prev > 1 && isValid next more
                  (Just next) :: more ->
                    next - prev == 1 && isValid next more
                  [] ->
                    True
                  _ ->
                    False
            in
            case items of
              (Just first) :: rest ->
                isValid first rest |> Expect.equal True
              _ ->
                Expect.fail "Must start with a page number"
        )
    ]
