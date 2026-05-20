module Main exposing (main)

import Browser
import Html exposing (..)
import Html.Events exposing (..)
import Html.Attributes exposing (..)
import String exposing (..)
import List exposing (..)
import Char exposing (..)


type alias Model =
    {n: String, mode: String, answer: String}


initialModel : Model
initialModel =
    {n = "0", mode = "ctf", answer = "Nothing to calculate yet."}

type Msg = ChangeN String | ChangeMode String | Calculate

polishHelper: Char -> Maybe Char
polishHelper ch = 
    if (isDigit ch) == True then Just ch else Nothing

polish: String -> String
polish val = 
    let
        list_val = toList val
        fix = List.filterMap polishHelper list_val
    in
        fromList fix

convert: String -> String -> String 
convert mode n = 
    let 
        num = Maybe.withDefault 0 (String.toFloat n)
    in
    if mode == "ctf" then
        String.fromFloat ((num * 1.8) + 32)
    else if mode == "ftc" then
        String.fromFloat ((num - 32) / 1.8)
    else
        "0"

update : Msg -> Model -> Model
update msg model =
    case msg of
        ChangeN newNumber ->
            {model | n = polish newNumber}
            
        ChangeMode newMode -> 
            {model | mode = newMode}
            
        Calculate ->
            {model | answer = convert model.mode model.n}

view : Model -> Html Msg
view model =
    div [] [
        input [value model.n, onInput ChangeN] [],
        div [style "padding" "5px"] [
            select [onInput ChangeMode] [
                option [value "ctf"] [text "Celcius to Fahrenheit"],
                option [value "ftc"] [text "Fahrenheit to Celcius"]
            ],
            button [onClick Calculate] [text "convert"] 
        ],
        div [] [text model.answer]  
    ]
   
main : Program () Model Msg
main =
    Browser.sandbox
        { init = initialModel
        , view = view
        , update = update
        }