module RomanNumeral exposing (toRoman)

import String


toRoman : Int -> String
toRoman number =
    List.foldl step ( number, "" ) numeralValues
        |> Tuple.second


step : ( Int, String ) -> ( Int, String ) -> ( Int, String )
step ( value, numeral ) ( remaining, result ) =
    let
        count =
            remaining // value
    in
    ( remaining - count * value, result ++ String.repeat count numeral )


numeralValues : List ( Int, String )
numeralValues =
    [ ( 1000, "M" )
    , ( 900, "CM" )
    , ( 500, "D" )
    , ( 400, "CD" )
    , ( 100, "C" )
    , ( 90, "XC" )
    , ( 50, "L" )
    , ( 40, "XL" )
    , ( 10, "X" )
    , ( 9, "IX" )
    , ( 5, "V" )
    , ( 4, "IV" )
    , ( 1, "I" )
    ]
