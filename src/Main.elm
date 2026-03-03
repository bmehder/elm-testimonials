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


type alias SelectedIndex =
    Int


type alias ListLength =
    Int


type alias ErrorMsg =
    String


type Model
    = Loaded
        { testimonials : List Testimonial
        , index : SelectedIndex
        }
    | Failed ErrorMsg


type Msg
    = Prev
    | Next


testimonialDecoder : Decode.Decoder Testimonial
testimonialDecoder =
    Decode.map2 Testimonial
        (Decode.field "body" Decode.string)
        (Decode.field "email" Decode.string)


testimonialsDecoder : Decode.Decoder (List Testimonial)
testimonialsDecoder =
    Decode.list testimonialDecoder



-- INIT


init : Decode.Value -> ( Model, Cmd Msg )
init flags =
    case Decode.decodeValue testimonialsDecoder flags of
        Ok testimonials ->
            case testimonials of
                [] ->
                    ( Failed "No testimonials were provided."
                    , Cmd.none
                    )

                _ ->
                    ( Loaded
                        { testimonials = testimonials
                        , index = 0
                        }
                    , Cmd.none
                    )

        Err error ->
            ( Failed (Decode.errorToString error)
            , Cmd.none
            )



-- UPDATE


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case model of
        Loaded state ->
            let
                listLength : ListLength
                listLength =
                    List.length state.testimonials
            in
            case msg of
                Next ->
                    ( Loaded
                        { state
                            | index = nextIndex listLength state.index
                        }
                    , Cmd.none
                    )

                Prev ->
                    ( Loaded
                        { state
                            | index = prevIndex listLength state.index
                        }
                    , Cmd.none
                    )

        _ ->
            ( model, Cmd.none )


nextIndex : ListLength -> SelectedIndex -> SelectedIndex
nextIndex length index =
    modBy length (index + 1)


prevIndex : ListLength -> SelectedIndex -> SelectedIndex
prevIndex length index =
    modBy length (index - 1 + length)



-- VIEW


view : Model -> Html Msg
view model =
    let
        content =
            case model of
                Failed err ->
                    viewError err

                Loaded state ->
                    getCurrent state |> viewCard
    in
    div
        [ class "testimonials"
        , attribute "role" "region"
        , attribute "aria-roledescription" "carousel"
        , attribute "aria-label" "Testimonials"
        ]
        [ div [ class "layout" ]
            [ viewNavButton Prev
            , content
            , viewNavButton Next
            ]
        ]


viewError : ErrorMsg -> Html Msg
viewError errorMsg =
    div
        [ class "card"
        , attribute "aria-live" "polite"
        ]
        [ div [ class "error" ]
            [ text "Something went wrong loading testimonials." ]
        , div []
            [ text errorMsg ]
        ]


viewNavButton : Msg -> Html Msg
viewNavButton msg =
    let
        ( arrowPath, label ) =
            case msg of
                Next ->
                    ( "M9 6l6 6-6 6", "Next testimonial" )

                Prev ->
                    ( "M15 18l-6-6 6-6", "Previous testimonial" )
    in
    button
        [ class "nav-button"
        , type_ "button"
        , attribute "aria-label" label
        , onClick msg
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


viewCard : Testimonial -> Html Msg
viewCard testimonial =
    div
        [ class "card"
        , attribute "aria-live" "polite"
        ]
        [ blockquote []
            [ text testimonial.testimonial ]
        , div [ class "citation" ]
            [ text ("– " ++ testimonial.citation) ]
        ]


getCurrent :
    { testimonials : List Testimonial
    , index : SelectedIndex
    }
    -> Testimonial
getCurrent { index, testimonials } =
    case List.drop index testimonials |> List.head of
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
