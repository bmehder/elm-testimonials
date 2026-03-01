module Main exposing (main)

import Browser
import Html exposing (Html, blockquote, button, div, text)
import Html.Attributes exposing (attribute, class, type_)
import Html.Events exposing (onClick)
import Json.Decode as Decode
import Svg exposing (path, svg)
import Svg.Attributes exposing (d, fill, height, stroke, strokeWidth, viewBox, width)



-- MODEL


type alias Testimonial =
    { testimonial : String
    , citation : String
    }


type alias Model =
    { testimonials : List Testimonial
    , index : Int
    }


testimonialDecoder : Decode.Decoder Testimonial
testimonialDecoder =
    Decode.map2 Testimonial
        (Decode.field "testimonial" Decode.string)
        (Decode.field "citation" Decode.string)


testimonialsDecoder : Decode.Decoder (List Testimonial)
testimonialsDecoder =
    Decode.list testimonialDecoder



-- INIT


init : Decode.Value -> ( Model, Cmd Msg )
init flags =
    case Decode.decodeValue testimonialsDecoder flags of
        Ok testimonials ->
            ( { testimonials = testimonials
              , index = 0
              }
            , Cmd.none
            )

        Err _ ->
            ( { testimonials = []
              , index = 0
              }
            , Cmd.none
            )



-- UPDATE


type Msg
    = Prev
    | Next


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    let
        total =
            List.length model.testimonials
    in
    case msg of
        Next ->
            ( { model | index = nextIndex total model.index }
            , Cmd.none
            )

        Prev ->
            ( { model | index = prevIndex total model.index }
            , Cmd.none
            )


nextIndex : Int -> Int -> Int
nextIndex total index =
    modBy total (index + 1)


prevIndex : Int -> Int -> Int
prevIndex total index =
    modBy total (index - 1 + total)



-- VIEW


view : Model -> Html Msg
view testimonial =
    div
        [ class "testimonials"
        , attribute "role" "region"
        , attribute "aria-roledescription" "carousel"
        , attribute "aria-label" "Testimonials"
        ]
        [ div [ class "content text-align-center" ]
            [ navButton Prev
            , testimonialView <| getCurrent testimonial
            , navButton Next
            ]
        ]


navButton : Msg -> Html Msg
navButton msg =
    let
        ( arrowPath, label ) =
            case msg of
                Next ->
                    ( "M9 6l6 6-6 6", "Next testimonial" )

                Prev ->
                    ( "M15 18l-6-6 6-6", "Previous testimonial" )
    in
    button
        [ onClick msg
        , class "nav-button"
        , type_ "button"
        , attribute "aria-label" label
        ]
        [ svg
            [ viewBox "0 0 24 24"
            , width "20"
            , height "20"
            , fill "none"
            , stroke "currentColor"
            , strokeWidth "2.5"
            , attribute "aria-hidden" "true"
            , attribute "focusable" "false"
            ]
            [ path [ d arrowPath ] [] ]
        ]


testimonialView : Testimonial -> Html Msg
testimonialView testimonial =
    div
        [ class "testimonial flow"
        , attribute "aria-live" "polite"
        ]
        [ blockquote [ class "pretty text-align-center" ]
            [ text testimonial.testimonial ]
        , div [ class "citation" ]
            [ text ("– " ++ testimonial.citation) ]
        ]


getCurrent : Model -> Testimonial
getCurrent model =
    case List.drop model.index model.testimonials |> List.head of
        Just testimonial ->
            testimonial

        Nothing ->
            { testimonial = "", citation = "" }



-- MAIN


main : Program Decode.Value Model Msg
main =
    Browser.element
        { init = init
        , view = view
        , update = update
        , subscriptions = \_ -> Sub.none
        }
