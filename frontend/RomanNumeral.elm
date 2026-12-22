module RomanNumeral exposing (fromRoman)

import String


fromRoman : String -> Maybe Int
fromRoman roman =
    String.foldl step (Ok ( 0, 0 )) roman
        |> Result.map (\( total, _ ) -> total)
        |> Result.toMaybe


step : Char -> Result String ( Int, Int ) -> Result String ( Int, Int )
step char accumulated =
    Result.andThen
        (\( total, previous ) ->
            case numeralValue char of
                Nothing ->
                    Err ("Invalid Roman numeral: " ++ String.fromChar char)

                Just current ->
                    Ok
                        ( total + current - (if current > previous then 2 * previous else 0)
                        , current
                        )
        )
        accumulated


numeralValue : Char -> Maybe Int
numeralValue char =
    case char of
        'I' ->
            Just 1

        'V' ->
            Just 5

        'X' ->
            Just 10

        'L' ->
            Just 50

        'C' ->
            Just 100

        'D' ->
            Just 500

        'M' ->
            Just 1000

        _ ->
            Nothing
