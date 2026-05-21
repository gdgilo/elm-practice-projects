module Main exposing (main)

import Browser
import Html exposing (..)
import Html.Events exposing (..)
import Html.Attributes exposing (..)
import Http exposing (..)
import String exposing (..)

type alias Post = {id: Int, header: String, body: String}

type alias Model =
    {currentHeader: String, currentBody: String, t: Int, entries: List Post}

subscriptions : Model -> Sub Msg
subscriptions _ = Sub.none

init: () -> (Model, Cmd Msg)
init _ = ({currentHeader = "Enter Header Here", currentBody = "Generate a Drake quote", t = 0, entries = []}, Cmd.none)

type Msg = GetDrakeQuote | GotDrakeQuote (Result Http.Error String) | EditHeader String | NewPost | RemovePost Int

removeAt : Int -> List Post -> List Post
removeAt idx posts = 
    List.take idx posts ++ List.drop (idx + 1) posts

update : Msg -> Model -> (Model, Cmd Msg)
update msg model =
    case msg of
        GotDrakeQuote result -> 
            case result of
                Ok res -> ({model | currentBody = res}, Cmd.none)
                Err err -> ({model | currentBody = "Error -9999"}, Cmd.none)
        GetDrakeQuote -> 
            (model, fetch)
        EditHeader header ->
            ({model | currentHeader = header}, Cmd.none)
        NewPost ->
            ({model | entries = model.entries ++ [{id = model.t, header = model.currentHeader, body = model.currentBody}], t = model.t+1}, Cmd.none)
        RemovePost idx -> 
            ({model | entries = removeAt idx model.entries}, Cmd.none)
         

view : Model -> Html Msg
view model =
    div [] [
        p [style "font-size" "larger", style "color" "blue"] [text "DrakeBook"],
        input [value model.currentHeader, onInput EditHeader] [],
        button [onClick GetDrakeQuote] [text "Get Quote!"],  
        button [onClick NewPost] [text "Post"],
        div [style "display" "grid", style "grid-template-columns" "1fr 1fr 1fr"] ([
            div [
                style "width" "200px",
                style "height" "200px",
                style "padding" "20px",
                style "border" "thick double black",
                style "border-radius" "8px"
            ] [p [] [text ("ID " ++ fromInt model.t ++ ": " ++ model.currentHeader)], p [] [text model.currentBody]]  
        ] ++ List.indexedMap noteHelper model.entries)
    ]

noteHelper: Int -> Post -> Html Msg
noteHelper idx post =  
    let
        header = post.header
        body = post.body
        id = post.id
    in
    div [
        style "width" "200px",
        style "height" "200px",
        style "padding" "20px",
        style "border" "thick double black",
        style "border-radius" "10px"       
    ] [
        p [] [text ("ID " ++ fromInt id ++ ": " ++ header)],
        button [onClick (RemovePost idx)] [text "Remove"],
        p [] [text body]
    ]



fetch: Cmd Msg
fetch = Http.get {
    url = "https://api.kanye.rest",
    expect = Http.expectString GotDrakeQuote
    }


main : Program () Model Msg
main =
    Browser.element
        {init = init
        ,view = view
        ,subscriptions = subscriptions
        ,update = update
        }