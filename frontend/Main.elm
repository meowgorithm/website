port module Main exposing (main)

import Browser
import Browser.Navigation as Nav
import Clock
import Html exposing (Html, a, div, em, footer, h1, li, p, span, text, ul)
import Html.Attributes exposing (class, classList, href)
import Html.Events exposing (onClick)
import Json.Decode as Decode
import RomanNumeral
import String
import Task
import Time
import Url


main : Program Decode.Value Model Msg
main =
    Browser.application
        { init = init
        , view = view
        , update = update
        , subscriptions = subscriptions
        , onUrlChange = UrlChanged
        , onUrlRequest = LinkClicked
        }


type alias Flags =
    { status : Int }


type Route
    = Home
    | NotFound
    | Forbidden
    | ServerError


type alias Model =
    { key : Nav.Key
    , route : Route
    , yearToggled : Bool
    , year : Maybe Int
    , now : Maybe Time.Posix
    }


type Msg
    = LinkClicked Browser.UrlRequest
    | UrlChanged Url.Url
    | ToggleYear
    | GotYear Int
    | GotTime Time.Posix
    | Tick Time.Posix


port setBodyClass : String -> Cmd msg


init : Decode.Value -> Url.Url -> Nav.Key -> ( Model, Cmd Msg )
init flags url key =
    let
        decodedFlags =
            Decode.decodeValue flagsDecoder flags
                |> Result.withDefault { status = 200 }

        route =
            routeForStatus decodedFlags.status url.path

        currentYear =
            Task.map (\time -> Time.toYear (Clock.newYork time) time) Time.now
                |> Task.perform GotYear

        currentTime =
            Task.perform GotTime Time.now
    in
    ( { key = key, route = route, yearToggled = False, year = Nothing, now = Nothing }
    , Cmd.batch [ setBodyClass (bodyClass route), currentYear, currentTime ]
    )


flagsDecoder : Decode.Decoder Flags
flagsDecoder =
    Decode.map (\status -> { status = status }) (Decode.field "status" Decode.int)


routeForStatus : Int -> String -> Route
routeForStatus status path =
    case status of
        200 ->
            routeForPath path

        403 ->
            Forbidden

        500 ->
            ServerError

        _ ->
            NotFound


routeForPath : String -> Route
routeForPath path =
    if path == "/" then
        Home

    else
        NotFound


bodyClass : Route -> String
bodyClass route =
    if route == Home then
        ""

    else
        "error"


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        LinkClicked urlRequest ->
            case urlRequest of
                Browser.Internal url ->
                    if url.path == "/" then
                        ( model, Nav.pushUrl model.key (Url.toString url) )

                    else
                        ( model, Nav.load (Url.toString url) )

                Browser.External address ->
                    ( model, Nav.load address )

        UrlChanged url ->
            let
                route =
                    routeForPath url.path

                cmd =
                    if route == model.route then
                        Cmd.none

                    else
                        setBodyClass (bodyClass route)
            in
            ( { model | route = route, yearToggled = False }, cmd )

        ToggleYear ->
            ( { model | yearToggled = not model.yearToggled }, Cmd.none )

        GotYear year ->
            ( { model | year = Just year }, Cmd.none )

        GotTime time ->
            ( { model | now = Just time }, Cmd.none )

        Tick time ->
            ( { model | now = Just time }, Cmd.none )


subscriptions : Model -> Sub Msg
subscriptions model =
    if model.route == Home then
        Time.every 1000 Tick

    else
        Sub.none


view : Model -> Browser.Document Msg
view model =
    case model.route of
        Home ->
            { title = "Christian Rocha", body = homePage model }

        NotFound ->
            { title = "404 Not Found"
            , body = errorPage "404 Not Found" "The resource you requested was not found on this server."
            }

        Forbidden ->
            { title = "403 Forbidden"
            , body = errorPage "403 Forbidden" "You are not allowed to taste the forbidden fruit."
            }

        ServerError ->
            { title = "500 Internal Server Error"
            , body = errorPage "500 Internal Server Error" "Something went wrong."
            }


errorPage : String -> String -> List (Html Msg)
errorPage heading message =
    [ h1 [] [ text heading ]
    , p [] [ text message ]
    ]


homePage : Model -> List (Html Msg)
homePage model =
    [ h1 [] [ text "Christian Rocha" ]
    , p []
        [ text "Christian is an "
        , em [] [ text "homme d’affaires" ]
        , text " and creative "
        , em [] [ text "tour de force" ]
        , text " who blurs the lines between business, art, design, and technology. "
        , text "He believes these disciplines go hand in hand by the nature of "
        , span [ class "no-widow" ] [ text "the practice." ]
        ]
    , p []
        [ text "He has founded two venture-backed companies, built very popular open source software, and created brands with "
        , span [ class "no-widow" ] [ text "cult-like followings." ]
        ]
    , p []
        [ text "Christian is currently the founder and "
        , span [ class "small-caps" ] [ text "CEO" ]
        , text " of "
        , a [ href "https://charm.land/" ] [ text "Charm" ]
        , text ". He was born in Los Angeles and lives and works "
        , span [ class "no-widow" ] [ text "in New York." ]
        ]
    , div [ class "bottom" ]
        [ div [ class "clock" ]
            [ Clock.view model.now
            , div [ class "clock-caption" ] [ text (clockCaption model.now) ]
            ]
        , footer []
            [ ul [ class "contact" ]
                [ li [] [ a [ href "https://linkedin.com/in/meowgorithm" ] [ text "LinkedIn" ] ]
                , li [] [ a [ href "https://github.com/meowgorithm" ] [ text "GitHub" ] ]
                , li [] [ a [ href "https://x.com/meowgorithm" ] [ text "X" ] ]
                ]
            , p [ class "fingerprint" ]
                [ a [ href "/pgp.asc" ]
                    [ span [ class "fingerprint-half" ] [ text "92B3 C5E8 3E30 9FE6 4CB2" ]
                    , span [ class "fingerprint-gap" ] [ text "  " ]
                    , span [ class "fingerprint-half" ] [ text "F833 589F 6FDD 5B82 0611" ]
                    ]
                ]
            , text "Copyright © "
            , span [ class "year", classList [ ( "roman", not model.yearToggled ) ], onClick ToggleYear ]
                [ text (yearText model.yearToggled model.year) ]
            , text " "
            , span [ class "copyright-name" ] [ text "Christian Rocha" ]
            ]
        ]
    ]


clockCaption : Maybe Time.Posix -> String
clockCaption maybeNow =
    "Christian is probably in New York."
        ++ (case maybeNow of
                Nothing ->
                    ""

                Just now ->
                    " It’s " ++ newYorkTime now ++ "."
           )


newYorkTime : Time.Posix -> String
newYorkTime now =
    let
        zone =
            Clock.newYork now

        twoDigits n =
            String.padLeft 2 '0' (String.fromInt n)
    in
    twoDigits (Time.toHour zone now) ++ ":" ++ twoDigits (Time.toMinute zone now)


yearText : Bool -> Maybe Int -> String
yearText yearToggled maybeYear =
    case ( yearToggled, maybeYear ) of
        ( True, Just year ) ->
            String.fromInt year

        ( False, Just year ) ->
            RomanNumeral.toRoman year

        ( _, Nothing ) ->
            ""
