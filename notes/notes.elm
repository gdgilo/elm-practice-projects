module Main exposing (main)

import Browser
import Html exposing (..)
import Html.Events exposing (..)
import Html.Attributes exposing (..)


type alias Model =
    {entries: List (String, String), body: String, header: String}


initialModel : Model
initialModel =
    {entries = [], body = "Insert Body Text Here", header = "Header?"}


type Msg
    = DeleteEntry Int | AddEntry | ChangeBody String | ChangeHeader String 

deleteEntryHelper: Int -> (Int, (String, String)) -> List (String, String) -> List (String, String)
deleteEntryHelper idx step state =
    let 
        current_idx = Tuple.first step
        next_entry = Tuple.second step
        (header, body) = next_entry
    in
    if current_idx == idx then state else state ++ [(header, body)]

deleteEntry: Int -> List (String, String) -> List (String, String)
deleteEntry idx entries = 
    List.foldl (deleteEntryHelper idx) [] (List.indexedMap Tuple.pair entries)

update : Msg -> Model -> Model
update msg model =
    case msg of
        DeleteEntry idx ->
            {model | entries = deleteEntry idx model.entries}
        AddEntry -> 
            {model | entries = model.entries ++ [(model.header, model.body)]}
        ChangeBody text ->
            {model | body = text}
        ChangeHeader text ->
            {model | header = text}
       
view : Model -> Html Msg
view model =
    div [] [
        p [style "font-size" "30px" ] [text "Notes"],
        div [
            style "margin" "10px",
            style "padding" "10px", 
            style "border" "solid black",
            style "width" "60vw",
            style "height" "30vh",
            style "overflow" "auto"
        ] [
            button [onClick AddEntry] [text "Add Note"],
            input [style "width" "18vw", onInput ChangeHeader, value model.header] [],
            div [] [textarea [style "max-width" "59vw", style "max-height" "22vh", onInput ChangeBody, value model.body] [] ]     
        ],
        div [
            style "display" "grid", 
            style "grid-template-columns" "23vw 23vw 23vw",
            style "grid-template-rows" "auto"
        ] (List.indexedMap convertEntry model.entries)
    ]
    


convertEntry: Int -> (String, String) -> Html Msg
convertEntry idx entry = 
    let 
        header = Tuple.first entry
        body = Tuple.second entry
    in
    div [
        style "padding" "10px", 
        style "border" "solid black",
        style "width" "20vw",
        style "height" "30vh",
        style "overflow" "auto"
        ] [
            button [onClick (DeleteEntry idx)] [text "Remove Note?"],
            p [style "font-size" "15px"] [text header],
            p [] [text body]     
        ] 


main : Program () Model Msg
main =
    Browser.sandbox
        { init = initialModel
        , view = view
        , update = update
        }