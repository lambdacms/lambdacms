{-# LANGUAGE OverloadedStrings   #-}
{-# LANGUAGE QuasiQuotes         #-}
{-# LANGUAGE RankNTypes          #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell     #-}

module %PACKAGE%.%MODEL%.Handler.%MODEL%
    ( get%MODEL%AdminIndexR
    , get%MODEL%AdminNewR
    , post%MODEL%AdminNewR
    , get%MODEL%AdminEditR
    , patch%MODEL%AdminEditR
    , delete%MODEL%AdminEditR
    ) where

import           Data.Maybe              (fromJust, isJust, fromMaybe)
import           Data.Time               (UTCTime, getCurrentTime, utctDay)
import           LambdaCms.Core.Settings
import           %PACKAGE%.%MODEL%.Import
import qualified %PACKAGE%.%MODEL%.Message as Msg


get%MODEL%AdminIndexR    :: %MODEL%Handler Html
get%MODEL%AdminNewR      :: %MODEL%Handler Html
post%MODEL%AdminNewR     :: %MODEL%Handler Html
get%MODEL%AdminEditR     :: %MODEL%Id -> %MODEL%Handler Html
patch%MODEL%AdminEditR   :: %MODEL%Id -> %MODEL%Handler Html
delete%MODEL%AdminEditR  :: %MODEL%Id -> %MODEL%Handler Html

get%MODEL%AdminIndexR = liftHandler $ do
    can <- getCan
    (%LCC_MODEL%s :: [Entity %MODEL%]) <- runDB $ selectList [] []
    adminLayout $ do
        setTitleI Msg.%MODEL%Index
        $(widgetFile "index")

get%MODEL%AdminNewR = liftHandler $ do
    can <- getCan
    ct <- liftIO getCurrentTime
    (fWidget, enctype) <- generateFormPost $ %LCC_MODEL%Form Nothing ct
    adminLayout $ do
        setTitleI Msg.New%MODEL%
        $(widgetFile "new")

post%MODEL%AdminNewR = do
    ct <- liftIO getCurrentTime
    ((results, fWidget), enctype) <- liftHandler . runFormPost $ %LCC_MODEL%Form Nothing ct
    case results of
        FormSuccess %LCC_MODEL% -> do
            _ <- liftHandler . runDB $ insert %LCC_MODEL%
            liftHandler $ logAction =<< log%MODEL% %LCC_MODEL%
            liftHandler $ setMessageI Msg.SaveSuccess
            redirectSub $ %MODEL%AdminIndexR
        _ -> liftHandler $ do
            can <- getCan
            adminLayout $ do
                setTitleI Msg.New%MODEL%
                $(widgetFile "new")

get%MODEL%AdminEditR %LCC_MODEL%Id = liftHandler $ do
    %LCC_MODEL% <- runDB $ get404 %LCC_MODEL%Id
    can <- getCan
    ct <- liftIO getCurrentTime
    (fWidget, enctype) <- generateFormPost $ %LCC_MODEL%Form (Just %LCC_MODEL%) ct
    adminLayout $ do
        setTitleI Msg.Edit%MODEL%
        $(widgetFile "edit")

patch%MODEL%AdminEditR %LCC_MODEL%Id = do
    %LCC_MODEL% <- liftHandler . runDB $ get404 %LCC_MODEL%Id
    ct <- liftIO getCurrentTime
    ((results, fWidget), enctype) <- liftHandler . runFormPost $ %LCC_MODEL%Form (Just %LCC_MODEL%) ct
    case results of
        FormSuccess new%MODEL% -> do
            liftHandler $ runDB $ replace %LCC_MODEL%Id new%MODEL%
            liftHandler $ logAction =<< log%MODEL% new%MODEL%
            liftHandler $ setMessageI Msg.UpdateSuccess
            redirectSub $ %MODEL%AdminEditR %LCC_MODEL%Id
        _ -> liftHandler $ do
            can <- getCan
            adminLayout $ do
                setTitleI Msg.Edit%MODEL%
                $(widgetFile "edit")

delete%MODEL%AdminEditR %LCC_MODEL%Id = do
    %LCC_MODEL% <- liftHandler . runDB $ get404 %LCC_MODEL%Id
    liftHandler $ logAction =<< log%MODEL% %LCC_MODEL%
    _ <- liftHandler . runDB $ delete %LCC_MODEL%Id
    liftHandler $ setMessageI Msg.DeleteSuccess
    redirectSub $ %MODEL%AdminIndexR

%LCC_MODEL%Form :: Maybe %MODEL% -> UTCTime -> %MODEL%Form %MODEL%
%LCC_MODEL%Form m%MODEL% utct = renderBootstrap3 BootstrapBasicForm $ %MODEL%
    <$> areq textField (bfs Msg.Title) (%LCC_MODEL%Title <$> m%MODEL%)
    <*> pure (fromMaybe utct $ %LCC_MODEL%CreatedAt <$> m%MODEL%)
    <*  bootstrapSubmit (BootstrapSubmit Msg.Save " btn-success " [])
