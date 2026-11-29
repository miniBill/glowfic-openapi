module Route.Unread exposing (ActionData, Data, Model, Msg, RouteParams, route)

import BackendTask exposing (BackendTask)
import FatalError exposing (FatalError)
import Glowfic.Route
import GlowficApi.Extra
import GlowficApi.Types exposing (PostSummary)
import Head
import Head.Seo as Seo
import Html exposing (Html)
import Html.Attributes
import Monad
import Pages.Url
import PagesMsg exposing (PagesMsg)
import RouteBuilder exposing (App, StatelessRoute)
import Shared
import Time
import UrlPath
import View exposing (View)


type alias ActionData =
    Never


type alias Data =
    List PostSummary


type alias RouteParams =
    {}


type alias Model =
    {}


type alias Msg =
    ()


route : StatelessRoute RouteParams Data ActionData
route =
    RouteBuilder.single
        { head = head
        , data = data
        }
        |> RouteBuilder.buildNoState { view = view }


view : App Data ActionData {} -> Shared.Model -> View (PagesMsg ())
view app _ =
    { title = "Unread"
    , body =
        [ Html.node "style" [] [ Html.text style ]
        , app.data
            |> List.sortBy sortFunction
            |> List.concatMap viewUnread
            |> Html.div
                [ Html.Attributes.style "display" "grid"
                , Html.Attributes.style "grid-template-columns" "auto"
                ]
        ]
    }


style : String
style =
    """
    body {
        background-color: #211e2f;
        color:white;
        padding: 8px;
    }
    """


sortFunction : PostSummary -> Int
sortFunction post =
    post.tagged_at
        |> Time.posixToMillis
        |> negate


viewUnread : PostSummary -> List (Html msg)
viewUnread post =
    [ Html.a
        [ Html.Attributes.href (Glowfic.Route.postUnread post.id)
        ]
        [ Html.text post.subject ]
    ]


head : App Data ActionData RouteParams -> List Head.Tag
head _ =
    Seo.summary
        { canonicalUrlOverride = Nothing
        , siteName = "elm-pages"
        , image =
            { url = [ "images", "icon-png.png" ] |> UrlPath.join |> Pages.Url.fromPath
            , alt = "elm-pages logo"
            , dimensions = Nothing
            , mimeType = Nothing
            }
        , description = "Welcome to elm-pages!"
        , locale = Nothing
        , title = "elm-pages is running"
        }
        |> Seo.website


data : BackendTask FatalError Data
data =
    GlowficApi.Extra.getUnread
        |> Monad.run
