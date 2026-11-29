module Glowfic.Route exposing (character, icon, post, postUnread, reply, user)

import Id exposing (CharacterId, IconId, Id, PostId, ReplyId, UserId)


reply : Id ReplyId -> String
reply rid =
    "https://glowfic.com/replies/" ++ Id.toString rid ++ "#reply-" ++ Id.toString rid


post : Id PostId -> String
post pid =
    "https://glowfic.com/posts/" ++ Id.toString pid


postUnread : Id PostId -> String
postUnread pid =
    "https://glowfic.com/posts/" ++ Id.toString pid ++ "?page=unread#unread"


character : Id CharacterId -> String
character cid =
    "https://glowfic.com/characters/" ++ Id.toString cid


icon : Id IconId -> String
icon iid =
    "https://glowfic.com/icons/" ++ Id.toString iid


user : Id UserId -> String
user uid =
    "https://glowfic.com/users/" ++ Id.toString uid
