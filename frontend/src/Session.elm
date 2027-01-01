module Session exposing
    ( Effect(..)
    , Flags
    , Session
    , Status(..)
    , connected
    , greeted
    , init
    , rejected
    , resumed
    , socketClosed
    , takenOver
    )

{-| Which seat this page holds and whether it is connected to it. Every change
returns what the app has to do about it.
-}

import WSMessage exposing (Resume, Token)


type alias Flags =
    { -- What the browser stored on an earlier visit.
      token : Maybe Token

    -- Tells this page apart from other tabs sharing the stored token.
    , tabId : String
    }


type Status
    = Connecting
    | Resuming
    | Connected
    | Reconnecting
    | TakenOver


type alias Session =
    { status : Status
    , stored : Maybe Token

    -- Issued to the current socket, and kept only if resuming fails.
    , fresh : Maybe Token
    , tabId : String

    -- Whether this page has had the seat, so that getting it back must not
    -- take it from a page that claimed it since.
    , held : Bool
    }


type Effect
    = SendResume Resume
    | StoreToken Token
    | Disconnect


init : Flags -> Session
init flags =
    { status = Connecting
    , stored = flags.token
    , fresh = Nothing
    , tabId = flags.tabId
    , held = False
    }


{-| A page with a seat and a working connection, for views built by hand.
-}
connected : Session
connected =
    { status = Connected, stored = Nothing, fresh = Nothing, tabId = "", held = False }


{-| The server has issued a token to a new socket.
-}
greeted : Token -> Session -> ( Session, List Effect )
greeted token session =
    case ( session.status, session.stored ) of
        ( TakenOver, _ ) ->
            ( session, [] )

        ( _, Nothing ) ->
            keep token session

        ( _, Just stored ) ->
            ( { session | status = Resuming, fresh = Just token }
            , [ SendResume { token = stored, tabId = session.tabId, reconnect = session.held } ]
            )


keep : Token -> Session -> ( Session, List Effect )
keep token session =
    ( { session | status = Connected, stored = Just token, fresh = Nothing, held = True }
    , [ StoreToken token ]
    )


resumed : Session -> Session
resumed session =
    { session | status = Connected, fresh = Nothing, held = True }


{-| The server does not know the stored token, so start over.
-}
rejected : Session -> ( Session, List Effect )
rejected session =
    case session.fresh of
        Just token ->
            keep token session

        Nothing ->
            ( session, [] )


takenOver : Session -> ( Session, List Effect )
takenOver session =
    ( { session | status = TakenOver }, [ Disconnect ] )


socketClosed : Session -> Session
socketClosed session =
    case session.status of
        TakenOver ->
            session

        _ ->
            { session | status = Reconnecting }
