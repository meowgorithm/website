module Clock exposing (newYork, view)

import Svg exposing (Svg)
import Svg.Attributes as Attr
import Time


type alias RadialLine =
    { start : Float
    , end : Float
    , width : Float
    , color : String
    }


radius : Float
radius =
    50


diameter : Float
diameter =
    radius * 2


faceColor : String
faceColor =
    "#ffffff"


view : Maybe Time.Posix -> Svg msg
view maybeNow =
    let
        hands =
            case maybeNow of
                Nothing ->
                    []

                Just now ->
                    viewHands now

        viewBox =
            List.map String.fromFloat [ 0, 0, diameter, diameter ]
                |> String.join " "
    in
    Svg.svg
        [ Attr.viewBox viewBox ]
        [ viewFace
        , Svg.g [] viewMarks
        , Svg.g [] hands
        ]


viewFace : Svg msg
viewFace =
    Svg.circle
        [ Attr.cx <| String.fromFloat radius
        , Attr.cy <| String.fromFloat radius
        , Attr.r <| String.fromFloat radius
        , Attr.fill faceColor
        ]
        []


viewHands : Time.Posix -> List (Svg msg)
viewHands now =
    let
        zone =
            newYork now

        hour =
            Time.toHour zone now

        minute =
            toFloat <| Time.toMinute zone now

        second =
            toFloat <| Time.toSecond zone now

        hourTurns =
            toFloat (modBy 12 hour)
                / 12
                + minute
                / 720
                + second
                / 43200

        minuteTurns =
            minute / 60 + second / 3600

        secondTurns =
            second / 60
    in
    [ drawRadialLine hourHand hourTurns
    , drawRadialLine minuteHand minuteTurns
    , drawRadialLine secondHand secondTurns
    ]


viewMarks : List (Svg msg)
viewMarks =
    List.range 1 12
        |> List.map toFloat
        |> List.map (\n -> drawRadialLine mark (n / 12))


mark : RadialLine
mark =
    { start = 27
    , end = 45
    , width = 1
    , color = "#5a3a22"
    }


hourHand : RadialLine
hourHand =
    { start = -5
    , end = 26
    , width = 1
    , color = "#5a3a22"
    }


minuteHand : RadialLine
minuteHand =
    { start = -5
    , end = 38
    , width = 1
    , color = "#7a5233"
    }


secondHand : RadialLine
secondHand =
    { start = -5
    , end = 44
    , width = 1
    , color = "#262626"
    }


drawRadialLine : RadialLine -> Float -> Svg msg
drawRadialLine line turns =
    let
        t =
            2 * pi * (turns - 0.25)

        f : (Float -> Float) -> Float -> String
        f fn length =
            String.fromFloat
                (if length == 0 then
                    radius

                 else
                    radius + length * fn t
                )
    in
    Svg.line
        [ Attr.x1 <| f cos line.start
        , Attr.y1 <| f sin line.start
        , Attr.x2 <| f cos line.end
        , Attr.y2 <| f sin line.end
        , Attr.stroke line.color
        , Attr.strokeWidth <| String.fromFloat line.width
        , Attr.strokeLinecap "butt"
        ]
        []


newYork : Time.Posix -> Time.Zone
newYork posix =
    let
        year =
            Time.toYear Time.utc posix
    in
    Time.customZone -300
        [ { start = dstEnd year - 1, offset = -300 }
        , { start = dstStart year - 1, offset = -240 }
        ]


dstStart : Int -> Int
dstStart year =
    atUtc year 3 (nthSunday year Time.Mar 2) 7


dstEnd : Int -> Int
dstEnd year =
    atUtc year 11 (nthSunday year Time.Nov 1) 6


nthSunday : Int -> Time.Month -> Int -> Int
nthSunday year month count =
    let
        monthIndex =
            monthNumber month

        weekday =
            weekdayNumber (Time.toWeekday Time.utc (Time.millisToPosix (atUtcMillis year monthIndex 1 0)))

        firstSunday =
            1 + modBy 7 (7 - weekday)
    in
    firstSunday + (count - 1) * 7


atUtc : Int -> Int -> Int -> Int -> Int
atUtc year month day hour =
    (daysFromCivil year month day * 24 + hour) * minutesPerHour


atUtcMillis : Int -> Int -> Int -> Int -> Int
atUtcMillis year month day hour =
    atUtc year month day hour * 60 * 1000


minutesPerHour : Int
minutesPerHour =
    60


weekdayNumber : Time.Weekday -> Int
weekdayNumber weekday =
    case weekday of
        Time.Mon ->
            1

        Time.Tue ->
            2

        Time.Wed ->
            3

        Time.Thu ->
            4

        Time.Fri ->
            5

        Time.Sat ->
            6

        Time.Sun ->
            0


monthNumber : Time.Month -> Int
monthNumber month =
    case month of
        Time.Jan ->
            1

        Time.Feb ->
            2

        Time.Mar ->
            3

        Time.Apr ->
            4

        Time.May ->
            5

        Time.Jun ->
            6

        Time.Jul ->
            7

        Time.Aug ->
            8

        Time.Sep ->
            9

        Time.Oct ->
            10

        Time.Nov ->
            11

        Time.Dec ->
            12


daysFromCivil : Int -> Int -> Int -> Int
daysFromCivil year month day =
    let
        adjustedYear =
            if month <= 2 then
                year - 1

            else
                year

        era =
            adjustedYear // 400

        yearOfEra =
            adjustedYear - era * 400

        shiftedMonth =
            month + monthShift month

        dayOfYear =
            (153 * shiftedMonth + 2) // 5 + day - 1

        dayOfEra =
            yearOfEra * 365 + yearOfEra // 4 - yearOfEra // 100 + dayOfYear
    in
    era * 146097 + dayOfEra - 719468


monthShift : Int -> Int
monthShift month =
    if month > 2 then
        -3

    else
        9
