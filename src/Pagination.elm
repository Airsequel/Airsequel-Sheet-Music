module Pagination exposing (paginationWindow)

{-| Page numbers to display, with `Nothing` marking an ellipsis gap.
Always keeps the first and last page plus a small window around the
current page, e.g. `1 … 4 5 6 … 10`.
-}
paginationWindow : Int -> Int -> List (Maybe Int)
paginationWindow current total =
  let
    windowSize =
      3

    start =
      clamp 1 (Basics.max 1 (total - windowSize + 1)) (current - 1)

    end =
      Basics.min (start + windowSize - 1) total

    numbers =
      (1 :: List.range start end ++ [ total ])
        |> dedupeSorted
  in
  numbers
    |> List.foldr
        (\n acc -> case acc of
            (Just next) :: _ ->
              if next - n > 1
                then Just n :: Nothing :: acc
                else Just n :: acc
            _ ->
              Just n :: acc
        )
        []


{-| Drop consecutive duplicates from an ascending list.
-}
dedupeSorted : List Int -> List Int
dedupeSorted =
  List.foldr
    (\x acc -> case acc of
        y :: _ ->
          if x == y
            then acc
            else x :: acc
        [] ->
          [ x ]
    )
    []
