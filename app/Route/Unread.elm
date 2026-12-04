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
        [ Html.node "link" [ Html.Attributes.rel "stylesheet", Html.Attributes.href "/unread.css" ] []
        , app.data
            |> List.sortBy sortFunction
            |> List.concatMap viewUnread
            |> (++)
                [ Html.span [ Html.Attributes.class "header" ] [ Html.text "Thread" ]
                , Html.span [ Html.Attributes.class "header" ] [ Html.text "Replies" ]
                , Html.span [ Html.Attributes.class "header" ] [ Html.text "Unread" ]
                ]
            |> Html.div [ Html.Attributes.id "table" ]
        ]
    }


sortFunction : PostSummary -> ( Float, Int )
sortFunction post =
    ( toFloat (Maybe.withDefault 0 post.num_unread_replies)
        / toFloat post.num_replies
    , post.num_replies
    )


viewUnread : PostSummary -> List (Html msg)
viewUnread post =
    [ Html.a
        [ Html.Attributes.href (Glowfic.Route.postUnread post.id)
        ]
        [ Html.img [ Html.Attributes.src "https://dhtmoj33sf3e0.cloudfront.net/assets/icons/bullet_go-42ac6f786e6d496d709f623229ca9737992f2a39cc60250a598b337680d54beb.png" ] []
        , Html.text (" " ++ post.subject)
        ]
    , post.num_replies
        |> String.fromInt
        |> Html.text
        |> List.singleton
        |> Html.span []
    , Maybe.map String.fromInt post.num_unread_replies
        |> Maybe.withDefault ""
        |> Html.text
        |> List.singleton
        |> Html.span []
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
