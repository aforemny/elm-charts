module Main exposing (main)

import Browser
import Chart as C
import Chart.Attributes as CA
import Html exposing (Html)
import Http
import Json.Decode as Decode exposing (Decoder)
import Task exposing (Task)


type alias Flags =
    {}


type alias Model =
    { data : Maybe (Result Http.Error (List Float))
    }


type Msg
    = DataReceived (Result Http.Error (List Float))


main : Program Flags Model Msg
main =
    Browser.element
        { init = init
        , subscriptions = subscriptions
        , update = update
        , view = view
        }


init : Flags -> ( Model, Cmd Msg )
init _ =
    ( { data = Nothing }
    , Task.attempt DataReceived fetchData
    )


fetchData : Task Http.Error (List Float)
fetchData =
    let
        decoder =
            Decode.list Decode.float
    in
    Http.task
        { body = Http.emptyBody
        , headers = []
        , method = "GET"
        , resolver =
            Http.stringResolver
                (\resp ->
                    case resp of
                        Http.BadUrl_ err ->
                            Err (Http.BadUrl err)

                        Http.Timeout_ ->
                            Err Http.Timeout

                        Http.NetworkError_ ->
                            Err Http.NetworkError

                        Http.BadStatus_ status _ ->
                            Err (Http.BadStatus status.statusCode)

                        Http.GoodStatus_ _ string ->
                            case Decode.decodeString decoder string of
                                Ok x ->
                                    Ok x

                                Err decodeError ->
                                    Err (Http.BadBody (Decode.errorToString decodeError))
                )
        , timeout = Nothing
        , url = "http://localhost:8000/src/data.json"
        }


subscriptions : Model -> Sub Msg
subscriptions _ =
    Sub.none


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        DataReceived newData ->
            ( { model | data = Just newData }, Cmd.none )


view : Model -> Html Msg
view model =
    case model.data of
        Nothing ->
            Html.text ".."

        Just (Err _) ->
            Html.text "err!"

        Just (Ok data) ->
            C.chart
                [ CA.height 300
                , CA.width 300
                ]
                [ C.xTicks []
                , C.yTicks []
                , C.xLabels []
                , C.yLabels []
                , C.xAxis []
                , C.yAxis []
                , C.bars [] [ C.bar identity [] ] data
                ]
