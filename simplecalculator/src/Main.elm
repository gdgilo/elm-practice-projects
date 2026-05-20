module Main exposing (main)

import Browser
import Html exposing (..)
import Html.Events exposing (..)
import Html.Attributes exposing (..)
import String exposing (..)
import Maybe exposing (..)
import List exposing (..)
import Char exposing (isDigit)

type alias Model =
    {currentMode: String, values: List String}

initialModel: Model
initialModel =
    {currentMode = "+", values = ["", ""]}

type Msg
    = AddValue | ChangeMode String | RemoveValue Int | UpdateValue Int String 

removeAt: Int -> (Int, String) -> List String -> List String
removeAt idx step state = 
    let 
        next_idx = Tuple.first step
        next = Tuple.second step
    in
    if idx == next_idx then state else state ++ [next]
    
updateAt: Int -> String -> (Int, String) -> List String -> List String
updateAt idx new_value step state = 
    let 
        next_idx = Tuple.first step
        next = Tuple.second step
    in
    if idx == next_idx then state ++ [new_value] else state ++ [next]
    
fixHelper: Char -> Maybe Char
fixHelper ch = 
    if (isDigit ch) == True then Just ch else Nothing

fix: String -> String
fix input = 
    let 
        converted = List.filterMap fixHelper (toList input)    
    in
        fromList converted
        
        
update : Msg -> Model -> Model
update msg model =
    case msg of 
        AddValue -> 
            {model | values = model.values ++ [""]}
        
        ChangeMode newMode ->
            {model | currentMode = newMode}
        
        RemoveValue idx ->
            {model | values = 
                 List.foldl (removeAt idx) [] (List.indexedMap Tuple.pair model.values)}
        
        UpdateValue idx newValue ->
            let 
                fixed = fix newValue
            in
             {model | values = 
                 List.foldl (updateAt idx fixed) [] (List.indexedMap Tuple.pair model.values)}

view : Model -> Html Msg
view model =
    div [] [
        button [onClick AddValue] [text "Add a Value"],
        div [] (List.indexedMap convert model.values),
        div [] [text ("Final Answer: " ++ (result model.currentMode model.values))],
        select [onInput ChangeMode] [
            option [value "+"] [text "Add"],
            option [value "-"] [text "Subtract"],
            option [value "*"] [text "Multiply"],
            option [value "/"] [text "Divide"]
        ]  
    ] 
    
convert: Int -> String -> Html Msg
convert idx currentVal = 
    div [
        style "padding" "5px"
    ] [
        input [value currentVal, onInput (UpdateValue idx)] [text "Enter Number Here"],
        button [onClick (RemoveValue idx)] [text "Remove"] 
    ]
    
result: String -> List String -> String
result mode values = 
    let
        new_values_partial = List.map toInt values
        new_values = List.map (withDefault 0) new_values_partial
        value = 
            if mode == "+" then
                List.foldr (+) 0 new_values
            else if mode == "-" then 
                List.foldr (-) 0 new_values
            else if mode == "*" then 
                List.foldr (*) 1 new_values
            else List.foldr (//) 1 new_values
    in
    String.fromInt value
    
main : Program () Model Msg
main =
    Browser.sandbox
        { init = initialModel
        , view = view
        , update = update
        }
