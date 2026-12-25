-- | サインイン・サインアウトと、スマートフォンでの承認
module Interface.Tui.SignIn
    ( actorNames
    , identifier
    , usualSigner
    , startSignIn
    , signInHere
    , signOutHere
    , sessionExpired
    , expire
    , atPhone
    , approvingAtPhone
    )
where

import Brick.BChan (BChan, writeBChan)
import Brick.Types (EventM)
import Control.Concurrent.MVar (MVar, takeMVar, tryTakeMVar)
import Control.Exception (finally)
import Control.Monad (when)
import Control.Monad.State.Strict (get, put)
import Data.List (find)
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import Data.Time.Clock (UTCTime)

import Data.UUID.Types qualified as UUID

import Domain.Actor
    ( ActorId
    , chooseSigner
    )
import Domain.Book (bookActors, bookMembership)
import Domain.Membership (membershipEpoch)
import Domain.Shared.Actor (signedOut)
import Domain.Shared.Id (Id (..), parseId)
import Infrastructure.OpenBook
import Interface.Catalog.Activity (Activity (..))
import Interface.Catalog.Actor.Phone (PhoneText (..), phoneText)
import Interface.Preferences (Preferences (..), sessionLength)
import Interface.Presenter.Actor.Manage (presentActorFailure)
import Interface.Presenter.Actor.Phone (PhoneAsk (..), localClock)
import Interface.Presenter.Book.Maintenance (Outcome (outcomeNotice))
import Interface.Presenter.Notice (Notice (..), Tone (..))
import Interface.Tui.Screen
import Interface.Tui.State
import Interface.Tui.Transit
import Interface.View.Name (Name (..))
import Query.ActorView (ActorView (..), actorViews)


-- | この帳簿の、停止していない利用者（Actor ID と表示名）。
actorNames :: Tui -> [(Text, Text)]
actorNames t =
    [ (identifier (actorViewId actor), actorViewName actor)
    | actor <- actorViews (bookState t)
    , actorViewActive actor
    ]


identifier :: Id k -> Text
identifier (Id uuid) = UUID.toText uuid


-- | 選ばずにサインインするときの利用者（'chooseSigner'）。設定の既定の利用者を読めなければ決めない。
usualSigner :: Tui -> Maybe ActorView
usualSigner t = do
    usual <- traverse parseId (prefDefaultActor (prefs t))
    registry <- bookActors state
    signer <- chooseSigner registry (membershipEpoch (bookMembership state)) usual
    find ((== signer) . actorViewId) (actorViews state)
    where
        state = bookState t


-- | 画面を開いたとき：設定で求めていて、まだサインインしていなければ、サインインの画面を重ねる（Esc で飛ばせる）。
startSignIn :: EventM Name Tui ()
startSignIn = do
    t <- get
    when
        ( prefSignInAtStart (prefs t)
            && isJust (prefDefaultActor (prefs t))
            && isJust (usualSigner t)
            && isNothing (signedInUntil t)
        )
        (signInHere t)


signInHere :: Tui -> EventM Name Tui ()
signInHere t = case usualSigner t of
    Nothing -> put t {notice = Just (Notice Failed [phoneText (language t) SayNoDefault])}
    Just actor -> transit t SigningIn do
        result <-
            beginSession
                ( \organization digest candidates ->
                    atPhone (events t) (phoneStop t) (AskSignIn (actorViewName actor)) \options ->
                        phoneSignIn options organization digest candidates
                )
                (sessionLength (prefs t))
                (openedBook t)
                (actorViewId actor)
        pure \current -> case result of
            Left failure -> current {notice = Just (outcomeNotice (presentActorFailure (language current) failure))}
            Right (next, local) ->
                current {
                    openedBook = next
                    , signedInUntil = Just (localSessionExpiresAt local)
                    , notice =
                        Just
                            ( Notice
                                Succeeded
                                [ phoneText
                                    (language current)
                                    (SaySignedIn (localClock (timeZone current) (localSessionExpiresAt local)) (actorViewName actor))
                                ]
                            )
                    }


signOutHere :: Tui -> EventM Name Tui ()
signOutHere t = transit t SigningOut do
    result <- endSession (openedBook t)
    pure \current -> case result of
        Left failure -> current {notice = Just (outcomeNotice (presentActorFailure (language current) failure))}
        Right Nothing -> current {notice = Just (Notice Failed [phoneText (language current) SayNotSignedIn])}
        Right (Just next) ->
            current {
                openedBook = next
                , signedInUntil = Nothing
                , notice = Just (Notice Succeeded [phoneText (language current) SaySignedOut])
                }


sessionExpired :: UTCTime -> Tui -> Bool
sessionExpired now t = isNothing (pending t) && maybe False (<= now) (signedInUntil t)


-- | 期限の過ぎたサインインを、本人確認なしの登録した利用者に戻す（サインインが続いているように見せない）。
expire :: Tui -> Tui
expire t =
    t {
        openedBook = (openedBook t) {openedActor = signedOut (openedActor (openedBook t))}
        , signedInUntil = Nothing
        , notice = Just (Notice Failed [phoneText (language t) SayExpired])
        }


{- | スマートフォンでの確認の間、画面に QR と進み具合を重ねる。@stop@ の合図でやめる。
待つのは遷移のスレッドで、画面は止まらない。
-}
atPhone
    :: BChan TuiEvent
    -> MVar ()
    -> PhoneAsk
    -> (Options -> IO (Either PasskeyFailure a))
    -> IO (Either PasskeyFailure a)
atPhone channel stop asked ceremony = do
    _ <- tryTakeMVar stop
    writeBChan channel (PhoneAsked asked)
    cancellable (takeMVar stop) (ceremony (phoneOptions (writeBChan channel . PhoneStepped)))
        `finally` writeBChan channel PhoneClosed


-- | 承認が要る操作で、同じ画面を重ねて承認を求める（6.25.5）。
approvingAtPhone :: BChan TuiEvent -> MVar () -> Maybe ActorId -> Presence
approvingAtPhone channel stop actor =
    Presence actor False \request ->
        atPhone channel stop (AskApproval (requestEvents request)) \options ->
            presenceConfirm (phonePresence options (const (pure ())) actor False) request
