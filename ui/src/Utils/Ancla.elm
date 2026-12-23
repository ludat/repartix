module Utils.Ancla exposing (irA)

import Browser.Dom
import Process
import Task exposing (Task)


irA : msg -> Maybe String -> Cmd msg
irA listo ancla =
    case ancla of
        Just id ->
            Task.attempt (\_ -> listo) (centrar id 30)

        Nothing ->
            Cmd.none


centrar : String -> Int -> Task Browser.Dom.Error ()
centrar id intentos =
    Browser.Dom.getElement id
        |> Task.andThen
            (\{ element, viewport } ->
                Browser.Dom.setViewport viewport.x (max 0 (element.y - (viewport.height - element.height) / 2))
            )
        |> Task.onError
            (\error ->
                if intentos > 0 then
                    Process.sleep 100 |> Task.andThen (\_ -> centrar id (intentos - 1))

                else
                    Task.fail error
            )
