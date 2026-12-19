{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE ViewPatterns #-}
{-# LANGUAGE ExplicitForAll #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE QuasiQuotes #-}

module Foundation where

import Import.NoFoundation
import Data.Kind            (Type)
import Database.Persist.Sql (ConnectionPool, runSqlPool)
import Text.Hamlet          (hamletFile)
import Text.Jasmine         (minifym)
import Control.Monad.Logger (LogSource)
import Control.Concurrent

-- Used only when in "auth-dummy-login" setting is enabled.
import Yesod.Auth.Dummy

-- modules for YesodAuthEmail instance
import           Yesod.Auth.Email
import           Network.Mail.Mime
import qualified Network.Mail.SMTP
import           Text.Shakespeare.Text         (stext)
import qualified Data.Text               
import qualified Data.Text.Lazy 
import           Text.Blaze.Html.Renderer.Utf8 (renderHtml)
import qualified Yesod.Auth.Message as Msg
import qualified Yesod.Auth.Extra  
import           Yesod.Form.Bootstrap3

import           Data.Either.Extra()
--import qualified Yesod.Auth.OAuth2 (getUserResponseJSON)
import qualified Yesod.Auth.OAuth2.Google
import qualified Yesod.Auth.OAuth2.ORCID
import Yesod.Default.Util   (addStaticContentExternal)
import Yesod.Core.Types     (Logger)
import qualified Yesod.Core.Unsafe as Unsafe
import qualified Data.CaseInsensitive as CI
import qualified Data.Text.Encoding as TE

-- | The foundation datatype for your application. This can be a good place to
-- keep settings and values requiring initialization before your application
-- starts running, such as database connections. Every handler will have
-- access to the data present here.
data App = App
    { appSettings    :: AppSettings
    , appStatic      :: Static -- ^ Settings for static file serving.
    , appConnPool    :: ConnectionPool -- ^ Database connection pool.
    , appHttpManager :: Manager
    , appLogger      :: Logger
    }

data MenuItem = MenuItem
    { menuItemLabel :: Text
    , menuItemRoute :: Route App
    , menuItemAccessCallback :: Bool
    }

data MenuTypes
    = NavbarLeft MenuItem
    | NavbarRight MenuItem
    | NavbarMiddle MenuItem
    | FooterLeft MenuItem
    | FooterRight MenuItem
    | FooterMiddle MenuItem

appName ::Text
appName = "Functor Network"
type Path = UserId  --For ease of modification

-- This is where we define all of the routes in our application. For a full
-- explanation of the syntax, please see:
-- http://www.yesodweb.com/book/routing-and-handlers
--
-- Note that this is really half the story; in Application.hs, mkYesodDispatch
-- generates the rest of the code. Please see the following documentation
-- for an explanation for this split:
-- http://www.yesodweb.com/book/scaffolding-and-the-site-template#scaffolding-and-the-site-template_foundation_and_application_modules
--
-- This function also generates the following type synonyms:
-- type Handler = HandlerFor App
-- type Widget = WidgetFor App ()

mkYesodData "App" $(parseRoutesFile "config/routes.yesodroutes")

-- | i18n
mkMessage "App" "messages" "en"

-- | A convenient synonym for creating forms.
type Form x = Html -> MForm (HandlerFor App) (FormResult x, Widget)

-- | A convenient synonym for database access functions.
type DB a = forall (m :: Type -> Type).
    (MonadUnliftIO m) => ReaderT SqlBackend m a

userEntryLayout :: UserId -> Widget -> Handler Html
userEntryLayout authorId widget = do
    maybeUserEntity <- maybeAuth
    author <- runDB $ get404 authorId
    mMaintenance<-runDB $ selectFirst [] [Desc MaintenanceFrom]
    master <- getYesod
    maybeMessage <- getMessage
    pc <- widgetToPageContent $ do
        addStylesheet $ StaticR css_bootstrap_min_css
        addStylesheet $ StaticR css_bootstrap_theme_css
        addScript $ StaticR js_bootstrap_min_js
        addScript $ StaticR js_bootstrap_theme_js
        $(widgetFile "user-entry")
    withUrlRenderer $(hamletFile "templates/default-layout-wrapper.hamlet")
-- Please see the documentation for the Yesod typeclass. There are a number
-- of settings which can be configured by overriding methods here.
instance Yesod App where
    -- Controls the base of generated URLs. For more information on modifying,
    -- see: https://github.com/yesodweb/yesod/wiki/Overriding-approot
    approot :: Approot App
    approot = ApprootRequest $ \app req ->
        case appRoot $ appSettings app of
            Nothing -> getApprootText guessApproot app req
            Just root -> root

    -- Store session data on the client in encrypted cookies,
    -- default session idle timeout is 120 minutes
    makeSessionBackend :: App -> IO (Maybe SessionBackend)
    makeSessionBackend _ = Just <$> defaultClientSessionBackend
        10080  -- timeout in minutes
        "config/client_session_key.aes"

    -- Yesod Middleware allows you to run code before and after each handler function.
    -- The defaultYesodMiddleware adds the response header "Vary: Accept, Accept-Language" and performs authorization checks.
    -- Some users may also want to add the defaultCsrfMiddleware, which:
    --   a) Sets a cookie with a CSRF token in it.
    --   b) Validates that incoming write requests include that token in either a header or POST parameter.
    -- To add it, chain it together with the defaultMiddleware: yesodMiddleware = defaultYesodMiddleware . defaultCsrfMiddleware
    -- For details, see the CSRF documentation in the Yesod.Core.Handler module of the yesod-core package.
    yesodMiddleware :: ToTypedContent res => Handler res -> Handler res
    yesodMiddleware = defaultYesodMiddleware

    defaultLayout :: Widget -> Handler Html
    defaultLayout widget = do
        maybeUserEntity <- maybeAuth
        let muid = entityKey <$> maybeUserEntity
        mMaintenance<-runDB $ selectFirst [] [Desc MaintenanceFrom]
        master <- getYesod
        mmsg <- getMessage

        mcurrentRoute <- getCurrentRoute
        mAuthorEntity<-routeUserEntity mcurrentRoute

        -- Get the breadcrumbs, as defined in the YesodBreadcrumbs instance.
        (title, parents) <- breadcrumbs
        (homeTitle, homeRoute)<- case mAuthorEntity of
            Just (Entity userId user) -> return (userName user, UserHomeR userId)
            Nothing -> return (appName, HomeR)

        -- Define the menu items of the header.
        let menuItems =
                case mAuthorEntity of
                    Just (Entity userId _) -> 
                        [ NavbarLeft $ MenuItem
                            { menuItemLabel = "Posts"
                            , menuItemRoute = UserEntriesR userId
                            , menuItemAccessCallback = True
                            }
                        , NavbarLeft $ MenuItem
                            { menuItemLabel = "Categories"
                            , menuItemRoute = CategoriesR userId
                            , menuItemAccessCallback = True
                            }
                        ]
                    _ -> 
                        [ NavbarLeft $ MenuItem
                            { menuItemLabel = "Posts"
                            , menuItemRoute = EntriesR
                            , menuItemAccessCallback = True
                            }
                        , NavbarLeft $ MenuItem
                            { menuItemLabel = "Members"
                            , menuItemRoute = UsersR
                            , menuItemAccessCallback = True
                            }
                        ]
                ++  case muid of 
                        Just uid ->
                            [ NavbarRight $ MenuItem
                                { menuItemLabel = "<span title='Write' class='hidden-xs'><svg xmlns='http://www.w3.org/2000/svg' width='16' height='16' fill='currentColor' viewBox='0 0 640 640'><!--!Font Awesome Free v7.3.1 by @fontawesome - https://fontawesome.com License - https://fontawesome.com/license/free Copyright 2026 Fonticons, Inc.--><path d='M535.6 85.7C513.7 63.8 478.3 63.8 456.4 85.7L432 110.1L529.9 208L554.3 183.6C576.2 161.7 576.2 126.3 554.3 104.4L535.6 85.7zM236.4 305.7C230.3 311.8 225.6 319.3 222.9 327.6L193.3 416.4C190.4 425 192.7 434.5 199.1 441C205.5 447.5 215 449.7 223.7 446.8L312.5 417.2C320.7 414.5 328.2 409.8 334.4 403.7L496 241.9L398.1 144L236.4 305.7zM160 128C107 128 64 171 64 224L64 480C64 533 107 576 160 576L416 576C469 576 512 533 512 480L512 384C512 366.3 497.7 352 480 352C462.3 352 448 366.3 448 384L448 480C448 497.7 433.7 512 416 512L160 512C142.3 512 128 497.7 128 480L128 224C128 206.3 142.3 192 160 192L256 192C273.7 192 288 177.7 288 160C288 142.3 273.7 128 256 128L160 128z'/></svg></span> <span class='hidden-sm'>Write</span>"
                                , menuItemRoute = NewUserEntryR
                                , menuItemAccessCallback = True
                                }
                            , NavbarRight $ MenuItem
                                { menuItemLabel = "<span title='Settings' class='hidden-xs'><svg xmlns='http://www.w3.org/2000/svg' width='16' height='16' fill='currentColor' viewBox='0 0 640 640'><!--!Font Awesome Free v7.3.1 by @fontawesome - https://fontawesome.com License - https://fontawesome.com/license/free Copyright 2026 Fonticons, Inc.--><path d='M259.1 73.5C262.1 58.7 275.2 48 290.4 48L350.2 48C365.4 48 378.5 58.7 381.5 73.5L396 143.5C410.1 149.5 423.3 157.2 435.3 166.3L503.1 143.8C517.5 139 533.3 145 540.9 158.2L570.8 210C578.4 223.2 575.7 239.8 564.3 249.9L511 297.3C511.9 304.7 512.3 312.3 512.3 320C512.3 327.7 511.8 335.3 511 342.7L564.4 390.2C575.8 400.3 578.4 417 570.9 430.1L541 481.9C533.4 495 517.6 501.1 503.2 496.3L435.4 473.8C423.3 482.9 410.1 490.5 396.1 496.6L381.7 566.5C378.6 581.4 365.5 592 350.4 592L290.6 592C275.4 592 262.3 581.3 259.3 566.5L244.9 496.6C230.8 490.6 217.7 482.9 205.6 473.8L137.5 496.3C123.1 501.1 107.3 495.1 99.7 481.9L69.8 430.1C62.2 416.9 64.9 400.3 76.3 390.2L129.7 342.7C128.8 335.3 128.4 327.7 128.4 320C128.4 312.3 128.9 304.7 129.7 297.3L76.3 249.8C64.9 239.7 62.3 223 69.8 209.9L99.7 158.1C107.3 144.9 123.1 138.9 137.5 143.7L205.3 166.2C217.4 157.1 230.6 149.5 244.6 143.4L259.1 73.5zM320.3 400C364.5 399.8 400.2 363.9 400 319.7C399.8 275.5 363.9 239.8 319.7 240C275.5 240.2 239.8 276.1 240 320.3C240.2 364.5 276.1 400.2 320.3 400z'/></svg></span> <span class='hidden-sm'>Settings</span>"
                                , menuItemRoute = SettingsR
                                , menuItemAccessCallback = True
                                }
                            , NavbarRight $ MenuItem
                                { menuItemLabel = "<span title='Home' class='hidden-xs'><svg xmlns='http://www.w3.org/2000/svg' width='16' height='16' fill='currentColor' viewBox='0 0 640 640'><!--!Font Awesome Free v7.3.1 by @fontawesome - https://fontawesome.com License - https://fontawesome.com/license/free Copyright 2026 Fonticons, Inc.--><path d='M341.8 72.6C329.5 61.2 310.5 61.2 298.3 72.6L74.3 280.6C64.7 289.6 61.5 303.5 66.3 315.7C71.1 327.9 82.8 336 96 336L112 336L112 512C112 547.3 140.7 576 176 576L464 576C499.3 576 528 547.3 528 512L528 336L544 336C557.2 336 569 327.9 573.8 315.7C578.6 303.5 575.4 289.5 565.8 280.6L341.8 72.6zM304 384L336 384C362.5 384 384 405.5 384 432L384 528L256 528L256 432C256 405.5 277.5 384 304 384z'/></svg></span> <span class='hidden-sm'>Home</span>"
                                , menuItemRoute = UserHomeR uid
                                , menuItemAccessCallback = (entityKey <$> mAuthorEntity) /= muid
                                }
                            ]
                        _ ->
                            [ NavbarRight $ MenuItem
                                { menuItemLabel = "<span title='Appearance'><svg xmlns='http://www.w3.org/2000/svg' width='16' height='16' fill='currentColor' viewBox='0 0 640 640'><!--!Font Awesome Free v7.3.1 by @fontawesome - https://fontawesome.com License - https://fontawesome.com/license/free Copyright 2026 Fonticons, Inc.--><path d='M512 320C512 214 426 128 320 128L320 512C426 512 512 426 512 320zM64 320C64 178.6 178.6 64 320 64C461.4 64 576 178.6 576 320C576 461.4 461.4 576 320 576C178.6 576 64 461.4 64 320z'/></svg></span> <span class='hidden-sm'>Appearance</span> <span class='caret'></span>"
                                , menuItemRoute = PageR "#"
                                , menuItemAccessCallback = True
                                }
                            , NavbarRight $ MenuItem
                                { menuItemLabel = "<span title='Sign in'><svg xmlns='http://www.w3.org/2000/svg' width='16' height='16' fill='currentColor' viewBox='0 0 640 640'><!--!Font Awesome Free v7.3.1 by @fontawesome - https://fontawesome.com License - https://fontawesome.com/license/free Copyright 2026 Fonticons, Inc.--><path d='M409 337C418.4 327.6 418.4 312.4 409 303.1L265 159C258.1 152.1 247.8 150.1 238.8 153.8C229.8 157.5 224 166.3 224 176L224 256L112 256C85.5 256 64 277.5 64 304L64 336C64 362.5 85.5 384 112 384L224 384L224 464C224 473.7 229.8 482.5 238.8 486.2C247.8 489.9 258.1 487.9 265 481L409 337zM416 480C398.3 480 384 494.3 384 512C384 529.7 398.3 544 416 544L480 544C533 544 576 501 576 448L576 192C576 139 533 96 480 96L416 96C398.3 96 384 110.3 384 128C384 145.7 398.3 160 416 160L480 160C497.7 160 512 174.3 512 192L512 448C512 465.7 497.7 480 480 480L416 480z'/></svg></span> <span class='hidden-sm'>Sign in</span>"
                                , menuItemRoute = AuthR LoginR
                                , menuItemAccessCallback = True
                                }
                            , NavbarRight $ MenuItem
                                { menuItemLabel = "<span title='Sign up'><svg xmlns='http://www.w3.org/2000/svg' width='16' height='16' fill='currentColor' viewBox='0 0 640 640'><!--!Font Awesome Free v7.3.1 by @fontawesome - https://fontawesome.com License - https://fontawesome.com/license/free Copyright 2026 Fonticons, Inc.--><path d='M285.7 368C384.2 368 464 447.8 464 546.3C464 562.7 450.7 576 434.3 576L77.7 576C61.3 576 48 562.7 48 546.3C48 447.8 127.8 368 226.3 368L285.7 368zM528 144C541.3 144 552 154.7 552 168L552 216L600 216C613.3 216 624 226.7 624 240C624 253.3 613.3 264 600 264L552 264L552 312C552 325.3 541.3 336 528 336C514.7 336 504 325.3 504 312L504 264L456 264C442.7 264 432 253.3 432 240C432 226.7 442.7 216 456 216L504 216L504 168C504 154.7 514.7 144 528 144zM256 312C189.7 312 136 258.3 136 192C136 125.7 189.7 72 256 72C322.3 72 376 125.7 376 192C376 258.3 322.3 312 256 312z'/></svg></span> <span class='hidden-sm'>Sign up</span>"
                                , menuItemRoute = AuthR registerR
                                , menuItemAccessCallback = True
                                }
                            ]
                ++  
                            [ FooterLeft $ MenuItem
                                { menuItemLabel = "About"
                                , menuItemRoute = PageR "About"
                                , menuItemAccessCallback = isNothing mAuthorEntity
                                }
                            , FooterLeft $ MenuItem
                                { menuItemLabel = "Network"
                                , menuItemRoute = HomeR
                                , menuItemAccessCallback = isJust mAuthorEntity
                                }
                            , FooterLeft $ MenuItem
                                { menuItemLabel = "Privacy"
                                , menuItemRoute = PageR "Privacy Policy"
                                , menuItemAccessCallback = True
                                }
                            , FooterLeft $ MenuItem
                                { menuItemLabel = "Tools"  
                                , menuItemRoute = PageR "Tools"
                                , menuItemAccessCallback = isNothing mAuthorEntity
                                }              
                            , FooterLeft $ MenuItem
                                { menuItemLabel = "Feedback"
                                , menuItemRoute = FeedbackR
                                , menuItemAccessCallback = True
                                }
                            , FooterRight $ MenuItem
                                { menuItemLabel = "<span><svg xmlns='http://www.w3.org/2000/svg' width='16' height='16' fill='currentColor' class='bi bi-mastodon' viewBox='0 0 16 16'><path d='M11.19 12.195c2.016-.24 3.77-1.475 3.99-2.603.348-1.778.32-4.339.32-4.339 0-3.47-2.286-4.488-2.286-4.488C12.062.238 10.083.017 8.027 0h-.05C5.92.017 3.942.238 2.79.765c0 0-2.285 1.017-2.285 4.488l-.002.662c-.004.64-.007 1.35.011 2.091.083 3.394.626 6.74 3.78 7.57 1.454.383 2.703.463 3.709.408 1.823-.1 2.847-.647 2.847-.647l-.06-1.317s-1.303.41-2.767.36c-1.45-.05-2.98-.156-3.215-1.928a4 4 0 0 1-.033-.496s1.424.346 3.228.428c1.103.05 2.137-.064 3.188-.189zm1.613-2.47H11.13v-4.08c0-.859-.364-1.295-1.091-1.295-.804 0-1.207.517-1.207 1.541v2.233H7.168V5.89c0-1.024-.403-1.541-1.207-1.541-.727 0-1.091.436-1.091 1.296v4.079H3.197V5.522q0-1.288.66-2.046c.456-.505 1.052-.764 1.793-.764.856 0 1.504.328 1.933.983L8 4.39l.417-.695c.429-.655 1.077-.983 1.934-.983.74 0 1.336.259 1.791.764q.662.757.661 2.046z'/></svg></span>"
                                , menuItemRoute = PageR "https://mathstodon.xyz/@dingc"
                                , menuItemAccessCallback = isNothing mAuthorEntity
                                }
                            , FooterRight $ MenuItem
                                { menuItemLabel = "<span><svg xmlns='http://www.w3.org/2000/svg' width='16' height='16' fill='currentColor' class='bi bi-twitter-x' viewBox='0 0 16 16'><path d='M12.6.75h2.454l-5.36 6.142L16 15.25h-4.937l-3.867-5.07-4.425 5.07H.316l5.733-6.57L0 .75h5.063l3.495 4.633L12.601.75Zm-.86 13.028h1.36L4.323 2.145H2.865z'/></svg></span>"
                                , menuItemRoute = PageR "https://x.com/functor_network"
                                , menuItemAccessCallback = isNothing mAuthorEntity
                                }
                            , FooterRight $ MenuItem
                                { menuItemLabel = "<span><svg xmlns='http://www.w3.org/2000/svg' width='24' height='24' fill='currentColor'  viewBox='0 0 640 640'><!--!Font Awesome Free v7.3.1 by @fontawesome - https://fontawesome.com License - https://fontawesome.com/license/free Copyright 2026 Fonticons, Inc.--><path d='M313.8 139C403.6 139 426.8 140.1 460.1 143.4C538.2 151.2 583.7 199.4 583.7 268.6L583.7 277.5C583.7 341.8 536.6 394.4 472.9 399.9C467.9 416.5 460.1 433.1 449.6 449.8C425.2 487.5 376.5 535.1 286.7 535.1L269 535.1C195.9 535.1 139.3 503.5 105.5 445.9C75.6 395.5 71.7 339.5 71.7 264.7C71.7 191 116.1 151.1 168.1 144.5C207.4 139.5 256.2 139 313.8 139zM313.8 180.6C253.4 180.6 210.2 181.1 177.5 186.1C131.5 192.8 113.2 218.8 113.2 265.3L113.4 291C114.6 348.3 120.5 388.1 140.9 425.5C167.5 474.8 215.7 493.7 270.6 493.7L287.8 493.7C359.8 493.7 394.8 458.8 414.1 428.3C423.5 412.8 431.8 395.6 436.3 374L439.6 360.2L459.5 360.2C503.8 360.2 542.1 324.2 542.1 278.2L542.1 269.9C542.1 218.4 509.9 191.2 454 184.6C422.4 181.8 403.6 180.7 313.8 180.7zM331 233.2C369.2 233.2 395.8 264.8 395.8 300.2C395.8 332.9 377.5 361.2 353.7 383.3C338.7 398.3 314.4 413.8 297.8 423.8C293.4 426.6 287.8 428.2 281.1 428.2C275.6 428.2 270.6 426.5 265.6 423.8C249 413.8 224.6 398.3 209.1 383.3C187.3 362.5 169.9 336.4 167.8 306.3L167.6 300.2C167.6 264.7 193.1 233.2 231.9 233.2C254.6 233.2 270.7 244.8 281.2 260.9C292.8 244.8 308.4 233.2 331.1 233.2zM453.5 229.3C481.8 229.3 497.3 245.9 497.3 272.5C497.3 299.1 481.8 315.2 453.5 315.2C444.6 315.2 439.7 310.2 439.7 303.5L439.7 240.9C439.7 234.2 444.7 229.3 453.5 229.3z'/></svg></span>"
                                , menuItemRoute = PageR "https://ko-fi.com/functor_network"
                                , menuItemAccessCallback = isNothing mAuthorEntity
                                }
                            ]

        let navbarLeftMenuItems = [x | NavbarLeft x <- menuItems]
        let navbarRightMenuItems = [x | NavbarRight x <- menuItems]
        let navbarMiddleMenuItems = [x | NavbarMiddle x <- menuItems]
        let footerLeftMenuItems = [x | FooterLeft x <- menuItems]
        let footerRightMenuItems = [x | FooterRight x <- menuItems]
        let footerMiddleMenuItems = [x | FooterMiddle x <- menuItems]      

        let navbarLeftFilteredMenuItems = [x | x <- navbarLeftMenuItems, menuItemAccessCallback x]
        let navbarRightFilteredMenuItems = [x | x <- navbarRightMenuItems, menuItemAccessCallback x]
        let navbarMiddleFilteredMenuItems = [x | x <- navbarMiddleMenuItems, menuItemAccessCallback x]
        let footerLeftFilteredMenuItems = [x | x <- footerLeftMenuItems, menuItemAccessCallback x]
        let footerRightFilteredMenuItems = [x | x <- footerRightMenuItems, menuItemAccessCallback x]
        let footerMiddleFilteredMenuItems = [x | x <- footerMiddleMenuItems, menuItemAccessCallback x]

        -- We break up the default layout into two components:
        -- default-layout is the contents of the body tag, and
        -- default-layout-wrapper is the entire page. Since the final
        -- value passed to hamletToRepHtml cannot be a widget, this allows
        -- you to use normal widget features in default-layout.

        pc <- widgetToPageContent $ do
            --addStylesheetRemote "https://cdn.jsdelivr.net/npm/bootstrap@3.3.7/dist/css/bootstrap.min.css"
            --addStylesheetRemote "https://fonts.googleapis.com/css?family=Lato:400,700,400italic"
            addStylesheet $ StaticR css_bootstrap_min_css
            --addStylesheet $ StaticR css_bootstrap_theme_css
            addScript $ StaticR js_bootstrap_min_js
            --addScript $ StaticR js_bootstrap_theme_js
            
            --addStylesheet $ StaticR css_entry_css
                                    -- ^ generated from @Settings/StaticFiles.hs@
            $(widgetFile "default-layout")
        withUrlRenderer $(hamletFile "templates/default-layout-wrapper.hamlet")

    -- The page to be redirected to when authentication is required.
    authRoute
        :: App
        -> Maybe (Route App)
    authRoute _ = Just $ AuthR LoginR

    isAuthorized
        :: Route App  -- ^ The route the user is visiting.
        -> Bool       -- ^ Whether or not this is a "write" request.
        -> Handler AuthResult
    -- Routes not requiring authentication.
    isAuthorized (AuthR _) _ = return Authorized
    isAuthorized HomeR _ = return Authorized
    isAuthorized FaviconR _ = return Authorized
    isAuthorized RobotsR _ = return Authorized
    isAuthorized (StaticR _) _ = return Authorized
    isAuthorized UsersR _ = return Authorized
    isAuthorized EntriesR _ = return Authorized
    isAuthorized FeedbackR _ = return Authorized
    isAuthorized (UserHomeR _) _ = return Authorized
    isAuthorized (UserEntriesR _) _ = return Authorized
    isAuthorized (CategoriesR _) _ = return Authorized
    --isAuthorized (UserPageR _ _) _ = return Authorized
    isAuthorized (UserEntryR _ _) _ = return Authorized
    isAuthorized (CommentsR _) _ = return Authorized
    isAuthorized (PageR _) _ = return Authorized
    isAuthorized (EditHelpR _) _ = return Authorized
    isAuthorized (ParseR _ _) _ = return Authorized
    isAuthorized (EditUserSubscriptionR _) _ = return Authorized
    isAuthorized (NewUserSubscriptionR _) _ = return Authorized
    isAuthorized (EditEntrySubscriptionR _) _ = return Authorized
    isAuthorized (NewEntrySubscriptionR _) _ = return Authorized
    isAuthorized (ToolR _) _ = return Authorized
    isAuthorized (UserFeedR _) _ = return Authorized
    isAuthorized SitemapR _ = return Authorized
    isAuthorized (DownloadR _ _) _ = return Authorized
    isAuthorized (LikeR _) _ = return Authorized
    --isAuthorized RedirectR _ = return Authorized

    -- Routes requiring authentication.
    --isAuthorized (EditUserPageR _) _ = isAuthenticated
    isAuthorized SettingsR _ = isAuthenticated
    isAuthorized EditUserAboutR _ = isAuthenticated
    isAuthorized AccountR _ = isAuthenticated
    isAuthorized FilesR _ = isAuthenticated
    isAuthorized (EditCommentR _) _ = isAuthenticated
    isAuthorized (EditFeedbackR _) _ = isAuthenticated
    isAuthorized NewUserEntryR _ = isAuthenticated
    isAuthorized NewCategoryR _ = isAuthenticated
    isAuthorized (TreeR _) _ = isAuthenticated
    isAuthorized (VoteR _) _ = isAuthenticated
    isAuthorized DataR _ = isAuthenticated
    
    -- owner routes
    isAuthorized (EditUserEntryR entryId) _ = isAdmin entryId
    isAuthorized (EditCategoryR entryId) _ = isAdmin entryId
    isAuthorized (LoginSettingR x) _ = isAdmin x
    isAuthorized (EmailSettingR x) _ = isAdmin x
    isAuthorized (FileR x) _ = isAdmin x
    isAuthorized (SubscriptionsR x) _ = isAdmin x

    -- app administrator routes
    isAuthorized (EditEntryR _ ) _ = isAppAdministrator
    isAuthorized (EditPageR _ ) _ = isAppAdministrator
    isAuthorized PagesR _ = isAppAdministrator
    isAuthorized MaintenanceR _ = isAppAdministrator
    isAuthorized (MaintainEntryR _ ) _ = isAppAdministrator
    isAuthorized SlugR _ = isAppAdministrator
    isAuthorized CacheR _ = isAppAdministrator
    
    -- This function creates static content files in the static folder
    -- and names them based on a hash of their content. This allows
    -- expiration dates to be set far in the future without worry of
    -- users receiving stale content.
    addStaticContent
        :: Text  -- ^ The file extension
        -> Text -- ^ The MIME content type
        -> LByteString -- ^ The contents of the file
        -> Handler (Maybe (Either Text (Route App, [(Text, Text)])))
    addStaticContent ext mime content = do
        master <- getYesod
        let staticDir = appStaticDir $ appSettings master
        addStaticContentExternal
            minifym
            genFileName
            staticDir
            (StaticR . flip StaticRoute [])
            ext
            mime
            content
      where
        -- Generate a unique filename based on the content itself
        genFileName lbs = "autogen-" ++ base64md5 lbs

    -- serve static files from a separate domain
    -- reference: https://www.yesodweb.com/book/yesod-typeclass
    urlParamRenderOverride site (StaticR s) _ =
        Just $ uncurry (joinPath site (appStaticRoot $ appSettings site)) $ renderRoute s
    urlParamRenderOverride _ _ _ = Nothing

    maximumContentLength _ (Just (FilesR)) = Just (256 * 1024 * 1024) -- 256MB
    maximumContentLength _ _               = Nothing -- default 2MB

    -- What messages should be logged. The following includes all messages when
    -- in development, and warnings and errors in production.
    shouldLogIO :: App -> LogSource -> LogLevel -> IO Bool
    shouldLogIO app _source level =
        return $
        appShouldLogAll (appSettings app)
            || level == LevelWarn
            || level == LevelError

    makeLogger :: App -> IO Logger
    makeLogger = return . appLogger

-- Define breadcrumbs.
instance YesodBreadcrumbs App where
    -- Takes the route that the user is currently on, and returns a tuple
    -- of the 'Text' that you want the label to display, and a previous
    -- breadcrumb route.
    breadcrumb
        :: Route App  -- ^ The route the user is visiting currently.
        -> Handler (Text, Maybe (Route App))
    
    breadcrumb route = case route of
        UserHomeR pathPiece -> do
            maybeUser <- runDB $ get pathPiece
            let siteName = case maybeUser of
                    Just user -> userName user
                    _ -> "Anonymous User"
            return (siteName, Just HomeR)
        --UserPageR pathPiece _-> parentLink pathPiece
        UserEntriesR pathPiece -> parentLink pathPiece
        HomeR -> return ("Home", Nothing)
        AuthR _ -> return ("Home", Just HomeR)
        _ -> return ("home", Nothing)

      where
        parentLink :: Path -> Handler (Text, Maybe (Route App))
        parentLink pathPiece = do
            maybeUser <- runDB $ get pathPiece
            return $ case maybeUser of
                Just user -> (userName user, Just (UserHomeR pathPiece))
                _ -> ("Anonymous User", Just (UserHomeR pathPiece))
            

-- How to run database actions.
instance YesodPersist App where
    type YesodPersistBackend App = SqlBackend
    runDB :: SqlPersistT Handler a -> Handler a
    runDB action = do
        master <- getYesod
        runSqlPool action $ appConnPool master

instance YesodPersistRunner App where
    getDBRunner :: Handler (DBRunner App, Handler ())
    getDBRunner = defaultGetDBRunner appConnPool

instance YesodAuth App where
    type AuthId App = UserId

    -- Where to send a user after successful login
    loginDest :: App -> Route App
    loginDest _ = HomeR
    -- Where to send a user after logout
    logoutDest :: App -> Route App
    logoutDest _ = HomeR
    -- Override the above two destinations when a Referer: header is present
    redirectToReferer :: App -> Bool
    redirectToReferer _ = True
    
    --onLogin :: (MonadHandler m, master ~ HandlerSite m) => m () 
    onLogin = do
        muid <- maybeAuthId
        case muid of 
            Just uid -> do
                urlRenderParam <- getUrlRenderParams
                addMessage "success" $ [hamlet|
                    You are now logged in. #
                    <a .alert-link.pull-right href=@{UserEntriesR uid}>My Blog
                |] urlRenderParam 
            _ -> addMessage "success" "You are now logged in."

    authenticate :: (MonadHandler m, HandlerSite m ~ App)
                 => Creds App -> m (AuthenticationResult App)
    authenticate creds = liftHandler $ do 
      mCurrentUserId<-maybeAuthId
      currentTime<-liftIO getCurrentTime
      msgRender<-getMessageRender
      runDB $ do
        let plugin= credsPlugin creds
            ident = credsIdent creds
        
        case plugin of 
            
            x| x=="email" || x=="email-verify" -> do
                mEmail<- getBy $ UniqueEmail ident
                case mEmail of
                    Just (Entity _ email) | emailVerified email -> do
                        let muid=emailUserId email
                        case muid of 
                            Just uid->do
                                update uid [UserLogged=.currentTime]
                                return $ Authenticated uid
                            _ -> return $ UserError Msg.InvalidEmailAddress 
                    _ -> return $ UserError Msg.InvalidEmailAddress
                     
            _ -> do                        
                x <- getBy $ UniqueLogin plugin ident
                case x of 
                    Just (Entity _ login) -> do
                        case loginUserId login of 
                            Just uid-> do
                                update uid [UserLogged=.currentTime]
                                return $ Authenticated uid
                            _ -> return $ UserError Msg.InvalidLogin
                    Nothing -> do
                        case mCurrentUserId of
                            Just uid -> do
                                _<-insert $ Login {loginIdent=ident,loginPlugin=plugin,loginUserId=Just uid,loginToken=Nothing,loginVerified=True,loginInserted=currentTime}
                                return $ Authenticated uid
                            Nothing -> do 
                                --let uIdent = ident <> "@" <> plugin
                                uid<-insert $ User
                                    {userName=""
                                    ,userAvatar=Nothing
                                    ,userPassword=Nothing
                                    --,userIdent=uIdent
                                    ,userInserted=currentTime
                                    ,userLogged=currentTime
                                    --,userAvatar=Nothing
                                    ,userEmail=Nothing
                                    ,userDefaultFormat=Format "tex"
                                    ,userDefaultPreamble=Just (Textarea "\\usepackage{amsmath, amssymb, amsfonts}\n\\newcommand{\\NN}{\\mathbb{N}}")
                                    ,userDefaultCitation=Nothing
                                    }
                                update uid [UserName=.(msgRender MsgUser <> " " <> (toPathPiece uid))]
                                {-case plugin of
                                    p| p `elem` ["google","orcid"] -> do
                                        case Yesod.Auth.Extra.pluginUserName <$> Yesod.Auth.OAuth2.getUserResponseJSON creds of
                                                Right n-> do
                                                    update uid [UserName=.n]
                                                    return ()
                                                _ -> return ()
                                        
                                    _ -> return ()-}
            
                                _<-insert $ Login {loginIdent=ident,loginPlugin=plugin,loginUserId=Just uid,loginToken=Nothing,loginVerified=True,loginInserted=currentTime}
                                return $ Authenticated uid
                                
    -- You can add other plugins like Google Email, email or OAuth here
    authPlugins :: App -> [AuthPlugin App]
    authPlugins app = [authEmail] ++ [
                --Yesod.Auth.OAuth2.Google.oauth2GoogleScopedWidget googleButtonWidget ["openid", "email", "profile"] (appGoogleClientId (appSettings app)) (appGoogleClientSecret (appSettings app))
                Yesod.Auth.OAuth2.Google.oauth2Google (appGoogleClientId (appSettings app)) (appGoogleClientSecret (appSettings app))
                , Yesod.Auth.OAuth2.ORCID.oauth2ORCID (appORCIDClientId (appSettings app)) (appORCIDClientSecret (appSettings app))
            ] ++ extraAuthPlugins
        -- Enable authDummy login if enabled.
        where 
            extraAuthPlugins = [authDummy | appAuthDummyLogin $ appSettings app]

instance YesodAuthEmail App where
    type AuthEmailId App = EmailId

    afterPasswordRoute _ = SettingsR
    
    addUnverified email verkey = liftHandler $ runDB $ do
        maybeUserId<-maybeAuthId
        currentTime<-liftIO getCurrentTime
        --forwardedFor <- lookupHeader "X-Forwarded-For"
        --request <- waiRequest
        --let client = Just $ show request
        insert $ Email 
            {
                emailUserId=maybeUserId
                , emailAddress=email
                , emailVerkey= (Just verkey) 
                , emailVerified=False
                , emailInserted=currentTime
                , emailClient = Nothing
            }

    sendVerifyEmail email verkey _ = liftHandler $ sendAppEmail email $ AppEmail subject text html
      where
        --workaround: It is the registration workflow if the key begins with "r"
        key = "r" <> verkey
        subject="Verify your email address"
        text =  [stext|
                    Please confirm your email address with the verification key below.

                    #{key}

                    Thank you,
                    
                    #{appName}
                |]
        html =  [shamlet|
                    <p>Please confirm your email address with the verification key below.
                    <div style="font-size:1.5em; font-weight:bold;">
                        #{key}
                    <p>Thank you,
                    <p>#{appName}
                |]

    sendForgotPasswordEmail email verkey _ = liftHandler $ sendAppEmail email $ AppEmail subject text html
      where
        --workaround: It is the forgot password workflow if the key begins with "f"
        key = "f" <> verkey
        subject="Verify your email address"
        text =  [stext|
                    Please confirm your email address with the verification key below.

                    #{key}

                    Thank you,
                    
                    #{appName}
                |]
        html =  [shamlet|
                    <p>Please confirm your email address with the verification key below.
                    <div style="font-size:1.5em; font-weight:bold;">
                        #{key}
                    <p>Thank you,
                    <p>#{appName}
                |]

    getVerifyKey = liftHandler . runDB . fmap (join . fmap emailVerkey) . get
    setVerifyKey lid key = liftHandler $ runDB $ update lid [EmailVerkey =. Just key]
    verifyAccount lid = liftHandler $ do
      currentTime<-liftIO getCurrentTime
      msgRender<-getMessageRender
      runDB $ do
        maybeEmail <- get lid
        
        case maybeEmail of 
            Just email -> do
                let insertNewUser = do
                        newUserId<-insert $ User 
                                {userName=""
                                ,userAvatar=Nothing
                                ,userPassword=Nothing
                                --,userIdent=emailAddress email
                                ,userInserted=currentTime
                                ,userLogged=currentTime
                                --,userAvatar=Nothing
                                ,userEmail=Just $ emailAddress email
                                ,userDefaultFormat=Format "md"
                                ,userDefaultPreamble=Just (Textarea "\\usepackage{amsmath, amssymb, amsfonts}\n\\newcommand{\\NN}{\\mathbb{N}}")
                                ,userDefaultCitation=Nothing
                                }
                        update newUserId [UserName=.(msgRender MsgUser <> " " <> toPathPiece newUserId)]
                        
                        return newUserId
                        {-case newUser of
                            Left (Entity uid _) -> return uid -- existing user
                            Right uid -> do -- newly added user
                                let name = (msgRender MsgUser) <>" " <> (toPathPiece uid)
                                _<-update uid [UserName=.name]
                                return uid-}

                uid <-  case emailUserId email of
                    Just uid-> do 
                        -- add another email to the existing account or reset the password
                        exisitence<-get uid
                        if isJust exisitence
                            then return uid
                            else insertNewUser
                    Nothing-> 
                        -- add a new user and a new login email
                        insertNewUser

                update lid $ 
                    [
                        EmailUserId =. Just uid
                        , EmailVerified =. True
                        , EmailVerkey =. Nothing
                    ]
                return $ Just uid
            Nothing -> return Nothing

    getPassword = liftHandler . runDB . fmap (join . fmap userPassword) . get
    setPassword uid pass = liftHandler . runDB $ update uid [UserPassword =. Just pass]
    getEmailCreds email = liftHandler $ runDB $ do     
        --liftIO $ putStrLn $ pack $ "show email"  
        mEmail <- getBy $ UniqueEmail email
        case mEmail of   
            Just (Entity eid e) -> do                
                let muid=emailUserId e
                status<-case muid of 
                    Nothing->return False
                    Just uid -> do
                        mUser<-get uid
                        return $ case mUser of
                            Just u | isJust (userPassword u)->True
                            _->False
                return $ Just EmailCreds
                    { emailCredsId = eid
                    , emailCredsAuthId = muid
                    , emailCredsStatus = status
                    , emailCredsVerkey = emailVerkey e
                    , emailCredsEmail = email
                    }
            _ -> return Nothing
    getEmail = liftHandler . runDB . fmap (fmap emailAddress) . get

    registerHandler = do
        (widget, enctype) <- generateFormPost registrationForm
        toParentRoute <- getRouteToParent
        muid<-maybeAuthId
        case muid of 
            Just _ ->
                authLayout $ do
                    setTitleI MsgNewEmail
                    [whamlet|
                        <p>_{Msg.EnterEmail}
                        <form #registerForm .form-inline method="post" action="@{toParentRoute registerR}" enctype=#{enctype}>
                                ^{widget}
                                <button .btn.btn-primary>_{MsgNewEmail}
                    |]
            Nothing -> 
                authLayout $ do
                    setTitleI Msg.RegisterLong
                    [whamlet|
                    <div .login-form-container>
                        <h3>_{Msg.Register}
                        <p>_{Msg.EnterEmail}
                        <form #registerForm method="post" action="@{toParentRoute registerR}" enctype=#{enctype}>
                                ^{widget}
                                
                        <label>
                            <input type=checkbox name=agree-required>
                            I agree to the <a href="@{PageR "Terms of Use"}">Terms</a> and <a href="@{PageR "Privacy Policy"}">Privacy Policy</a>                               
                        <button .btn.btn-primary disabled form=registerForm type=submit>_{Msg.Register}
                                
                    |]
                    loginStyle
                    loginWidget

        where
            
            registrationForm =  renderBootstrap3 BootstrapInlineForm $ Yesod.Auth.Extra.UserForm
                <$> areq emailField emailSettings Nothing    
            
            emailSettings = FieldSettings {
                    fsLabel = SomeMessage Msg.Email,
                    fsTooltip = Nothing,
                    fsId = Just "email",
                    fsName = Just "email",
                    fsAttrs = [("autofocus", ""), ("class", "form-control")]
                 }
            loginStyle=toWidget [lucius|
                .login-form-container{
                    margin: auto;    
                    width: 25em;    
                    padding: 0 2em;
                }
                .login-form-container input{
                    width:100%;
                    margin:0.5em 0;
                }   
                .login-form-container h3{
                    text-align:center;
                }
                .login-form-container button{
                    width:100%;
                    margin-bottom:1em;
                }

                .login-form-container input[type=checkbox]{
                    width: auto;
                    box-shadow: none;
                }
            |]
            loginWidget=toWidget [julius|
                //$(document).ready(function(){
                    $("input[name='agree-required']").change(function(){
                        if(this.checked){
                            $('button[type="submit"]').prop("disabled", false)
                        }else{
                            $('button[type="submit"]').prop("disabled", true)
                        }
                    });

                    $("#registerForm").submit(function(){
                        var agree = $("input[name='agree-required']").is(":checked");
                        if (!agree){
                            alert("Please agree to the Terms of Service and Privacy Policy.");
                            return false;
                        }
                    });
                //});
            |]

    forgotPasswordHandler = do
        (widget, enctype) <- generateFormPost forgotPasswordForm
        toParent <- getRouteToParent
        authLayout $ do
            setTitleI Msg.PasswordResetTitle
            [whamlet|
                <p>_{MsgEnterPasswordResetEmail}
                <form .form-inline method=post action=@{toParent forgotPasswordR} enctype=#{enctype}>
                    <div id="forgotPasswordForm">
                        ^{widget}
                        <button .btn .btn-primary>_{Msg.SendPasswordResetEmail}
            |]
        where
            forgotPasswordForm = renderBootstrap3 BootstrapInlineForm $ Yesod.Auth.Extra.ForgotPasswordForm
                <$> areq emailField emailSettings Nothing    

            emailSettings =
                FieldSettings {
                    fsLabel = SomeMessage Msg.ProvideIdentifier,
                    fsTooltip = Nothing,
                    fsId = Just "forgotPassword",
                    fsName = Just "email",
                    fsAttrs = [("autofocus", ""), ("class","form-control")]
                }

    normalizeEmailAddress _ = id -- if it = Data.Text.toLower, then also add a javascript to the login form to lowercase the email address
    emailLoginHandler toParent = do
        (widget, enctype) <- generateFormPost loginForm

        [whamlet|
        <div .login-form-container>
            <form method="post" action="@{toParent loginR}" enctype=#{enctype}>
                <div id="emailLoginForm">
                    ^{widget}
                    <div>
                        <button .btn.btn-primary type=submit>
                            _{MsgLogIn}  
                        <a .btn.btn-default href="@{toParent registerR}">
                            _{MsgRegisterLong}
                        <a .btn.btn-default href="@{toParent forgotPasswordR}">
                            _{MsgForgotPassword}
                        <div .or>
                            <span>_{MsgOr}
                        <a .google.btn.btn-default href="#">       
                            <img src=@{StaticR icons_google_logo_svg}>
                            <span>_{MsgSignInWithGoogle}
                        <a .orcid.btn.btn-default href="#">
                            <img src=@{StaticR icons_orcid_logo_svg}>
                            <span>_{MsgSignInWithORCID}
        |]
        toWidget [julius|
            $("a.google").attr("href", $("a:contains('google')").attr("href"));
            $("a:contains('google')").remove();
            $("a.orcid").attr("href", $("a:contains('orcid')").attr("href"));
            $("a:contains('orcid')").remove();
        |]
        loginStyle
        
        where
            --loginForm::Html -> MForm Handler (FormResult Yesod.Auth.Extra.UserLoginForm, Widget)
            loginForm = renderBootstrap3 BootstrapBasicForm $ Yesod.Auth.Extra.UserLoginForm
                    <$> areq emailField emailSettings Nothing  
                    <*> areq passwordField passwordSettings Nothing

            emailSettings = 
                FieldSettings {
                    fsLabel = SomeMessage Msg.Email,
                    fsTooltip = Nothing,
                    fsId = Just "email",
                    fsName = Just "email",
                    fsAttrs = [("autofocus", ""), ("class", "form-control")]
                }
            passwordSettings =
                FieldSettings {
                    fsLabel = SomeMessage Msg.Password,
                    fsTooltip = Nothing,
                    fsId = Just "password",
                    fsName = Just "password",
                    fsAttrs = [("class", "form-control")]
                }
            loginStyle=do
                {-toWidgetHead [hamlet|
                <link rel="preconnect" href="https://fonts.googleapis.com">
                <link rel="preconnect" href="https://fonts.gstatic.com" crossorigin>
                <link href="https://fonts.googleapis.com/css2?family=Roboto:wght@500&display=swap" rel="stylesheet">
                |]-}
                toWidget [lucius|
                .login-form-container{
                    margin: auto;    
                    width: 25em;        
                }
                .login-form-container{
                    padding:2.5em 2.5em 0
                }
                .login-form-container input, .login-form-container button, .google-button{
                    width:100%;
                    margin-bottom:1em;
                }
                .login-form-container a {
                    display:inline-block;
                    text-align:center;
                    width:100%;
                    margin:0.5em 0;
                }
                .login-form-container h3{
                    text-align:center;
                }
                .google img, .orcid img{
                    height: 1.5em;
                    margin-right:0.5em;
                }
                |]

    -- | Response after sending a confirmation email.
    confirmationEmailSentResponse identifier = do
        toParent <- getRouteToParent
        let toBeReplaced = "TOBEREPLACED"::Text
        verificationRoute <- liftHandler $ runDB $ do
            mEmail <- getBy $ UniqueEmail identifier
            case mEmail of   
                Just (Entity eid e) -> do                
                    hasSetPass <- case emailUserId e of 
                        Nothing->return False
                        Just uid -> do
                            mUser<-get uid
                            return $ case mUser of
                                Just u -> isJust (userPassword u)
                                _->False
                    return $ toParent $ verifyR (toPathPiece eid) toBeReplaced hasSetPass
                Nothing -> notFound
        
        mr <- getMessageRender
        selectRep $ do
            provideJsonMessage (mr (Msg.ConfirmationEmailSent identifier))
            provideRep $ authLayout $ do
              setTitleI Msg.ConfirmationEmailSentTitle
              [whamlet|
                <p>_{Msg.ConfirmationEmailSent identifier} _{MsgEnterVerificationKey}
                <div class="form-inline">
                    <div .form-group.required>
                        <label class="sr-only">_{MsgVerificationKey}
                        <input .form-control type=text name=key placeholder=_{MsgVerificationKey}>
                    <button #confirm-button .btn .btn-primary type=button>_{MsgConfirm}
                <hr>
                <p>Receive no email? There are some steps you can take:
                <ul>
                    <li> Wait a minute.
                    <li> Make sure you typed your email address correctly.
                    <li> Add our notification email <code>notification@functor.network</code> to your whitelist with your provider and try again.
                    <li> <a href=@{FeedbackR}>Feedback here</a>. We will help you out.
              |]
              toWidget [julius|
                $("input[name=key]").focus();
                $("#confirm-button").on("click", function(){
                    let key = $("input[name=key]").val();
                    let isForgotPasswordWorkflow;
                    if (key.charAt(0) == "f"){
                        isForgotPasswordWorkflow = true;
                    } else {
                        isForgotPasswordWorkflow = false;
                    }
                    let toBeReplaced = #{toBeReplaced};
                        verificationRoute = "@{verificationRoute}";
                        windowLocation = verificationRoute.replace(toBeReplaced, key.substr(1));
                    if (isForgotPasswordWorkflow){
                        window.location = windowLocation.replace("/has-set-pass","");
                    } else {
                        window.location.href = windowLocation;
                    }
                });
              |]

    needOldPassword _ =return False

    setPasswordHandler needOld = do
        messageRender <- getMessageRender
        toParent <- getRouteToParent
        selectRep $ do
            provideJsonMessage $ messageRender Msg.SetPass
            provideRep $ authLayout $ do
                (widget, enctype) <- generateFormPost setPasswordForm
                setTitleI Msg.SetPassTitle
                [whamlet|
                <div .login-form-container>
                    <h3>_{Msg.SetPass}
                    <form method="post" action="@{toParent setpassR}" enctype=#{enctype}>
                        ^{widget}
                |]
                loginStyle
      where
        setPasswordForm extra = do
            (currentPasswordRes, currentPasswordView) <- mreq passwordField currentPasswordSettings Nothing
            (newPasswordRes, newPasswordView) <- mreq passwordField newPasswordSettings Nothing
            (confirmPasswordRes, confirmPasswordView) <- mreq passwordField confirmPasswordSettings Nothing

            let passwordFormRes = Yesod.Auth.Extra.PasswordForm <$> currentPasswordRes <*> newPasswordRes <*> confirmPasswordRes
            let widget = do
                    [whamlet|
                        #{extra}
                        <div>
                            $if needOld
                                <div .form-group.required>
                                    <label>
                                        ^{fvLabel currentPasswordView}      
                                    ^{fvInput currentPasswordView}
                            <div .form-group.required>
                                <label>
                                    ^{fvLabel newPasswordView}                             
                                ^{fvInput newPasswordView}
                            <div .form-group.required>
                                <label>
                                    ^{fvLabel confirmPasswordView}
                                ^{fvInput confirmPasswordView}
                            <input .btn .btn-primary type=submit value=_{Msg.SetPassTitle}>
                    |]

            return (passwordFormRes, widget)
        currentPasswordSettings =
            FieldSettings {
                fsLabel = SomeMessage Msg.CurrentPassword,
                fsTooltip = Nothing,
                fsId = Just "currentPassword",
                fsName = Just "current",
                fsAttrs = [("autofocus", ""),("class","form-control")]
            }
        newPasswordSettings =
            FieldSettings {
                fsLabel = SomeMessage Msg.NewPass,
                fsTooltip = Nothing,
                fsId = Just "newPassword",
                fsName = Just "new",
                fsAttrs = [("autofocus", ""), (":not", ""), ("needOld:autofocus", ""), ("class","form-control")]
            }
        confirmPasswordSettings =
            FieldSettings {
                fsLabel = SomeMessage Msg.ConfirmPass,
                fsTooltip = Nothing,
                fsId = Just "confirmPassword",
                fsName = Just "confirm",
                fsAttrs = [("autofocus", ""), ("class","form-control")]
            }
        loginStyle=toWidget [lucius|
            .login-form-container{
                margin: auto;    
                width: 25em;    
                padding: 0 2.5em;
            }
            .login-form-container input{
                width:100%;
                margin:0.5em 0;
            }   
            .login-form-container h3{
                text-align:center;
            }
        |]
    
    checkPasswordSecurity :: AuthId site -> Text -> AuthHandler site (Either Text ())
    checkPasswordSecurity _ x
        | Data.Text.length x >= 8 = return $ Right ()
        | otherwise = return $ Left "Password must be at least 8 characters"

-- | send email 
data AppEmail = AppEmail
    { appEmailSubject :: Text
    , appEmailText :: Data.Text.Lazy.Text
    , appEmailHtml :: Html
    }
sendAppEmail ::  Text -> AppEmail -> Handler ()
sendAppEmail email appEmail= do
        master<-getYesod
        let systemEmailPassword=appEmailPassword $ appSettings master
            systemEmailHost=appEmailHost $ appSettings master
            systemEmailUser=appEmailUser $ appSettings master
            textMailPart = Part
                { partType = "text/plain; charset=utf-8"
                , partEncoding = None
                , partDisposition = DefaultDisposition
                , partContent = PartContent $ encodeUtf8 $ appEmailText appEmail
                , partHeaders = []
                }
            htmlMailPart = Part
                { partType = "text/html; charset=utf-8"
                , partEncoding = None
                , partDisposition = DefaultDisposition
                , partContent = PartContent $ renderHtml $ appEmailHtml appEmail
                , partHeaders = []
                }

        liftIO $ do
            _ <- forkIO $ do
                
                Network.Mail.SMTP.sendMailWithLoginTLS (unpack systemEmailHost) (unpack systemEmailUser) (unpack systemEmailPassword) (emptyMail $ Address Nothing systemEmailUser)
                    { mailTo = [Address Nothing email]
                    , mailHeaders =
                        [ ("Subject", appEmailSubject appEmail)
                        ]
                    , mailParts = [[textMailPart, htmlMailPart]]
                    }
                        
            return ()

-- | UTCTime to Date String
utcToDate :: UTCTime -> Text
utcToDate = Data.Text.pack . unwords . words . (formatTime defaultTimeLocale "%e %b %Y")

utcToDateTime :: UTCTime -> Text
utcToDateTime = Data.Text.pack . unwords . words . (formatTime defaultTimeLocale "%e %b %Y %H:%M")

-- | Access function to determine if a user is logged in.
isAuthenticated :: Handler AuthResult
isAuthenticated = do
    muid <- maybeAuthId
    return $ case muid of
        Nothing -> Unauthorized "You must login to access this page"
        Just _ -> Authorized

-- | Access function to determine if a user is administrator
class PersistEntity a => Administrator a where
    isAdministrator::Maybe UserId ->a->Bool

instance Administrator Login where
    isAdministrator maybeUserId login | isJust maybeUserId && maybeUserId == loginUserId login =  True
    isAdministrator _ _= False
instance Administrator Import.NoFoundation.Email where
    isAdministrator maybeUserId email | isJust maybeUserId && maybeUserId == emailUserId email && emailVerified email =  True
    isAdministrator _ _= False
instance Administrator File where
    isAdministrator maybeUserId file | maybeUserId == Just (fileUserId file) =  True
    isAdministrator _ _= False
instance Administrator Entry where
    isAdministrator maybeUserId entry | maybeUserId == Just (entryUserId entry) =  True
    isAdministrator _ _= False

isAdmin:: (Administrator a, PersistEntityBackend a ~ SqlBackend)=>Key a->Handler AuthResult
isAdmin key = do
    x<-runDB $ get404 key
    uid<-requireAuthId
    if isAdministrator (Just uid) x
        then return Authorized
        else permissionDeniedI MsgPermissionDenied

isSiteAdmin::Path->Handler AuthResult
isSiteAdmin piece=do
    muid<-maybeAuthId
    if muid == Just piece
        then return Authorized
        else permissionDeniedI MsgPermissionDenied

routeUserEntity :: Maybe (Route App) -> Handler (Maybe (Entity User))
routeUserEntity Nothing= return Nothing
routeUserEntity (Just route) 
    | "user" `member` routeAttrs route = case route of 
        UserHomeR userId -> returnEntityIfExist userId
        --UserPageR userId _ -> returnEntityIfExist userId
        CommentsR userId -> returnEntityIfExist userId
        UserEntriesR userId -> returnEntityIfExist userId
        CategoriesR userId -> returnEntityIfExist userId
        UserEntryR userId _ -> returnEntityIfExist userId
        _ -> do
            (userId, user) <- requireAuthPair
            return $ Just (Entity userId user)
    | otherwise = return Nothing

returnEntityIfExist :: (PersistEntityBackend val ~ SqlBackend, PersistEntity val) => Key val -> Handler (Maybe (Entity val))
returnEntityIfExist entityId = do
    mEntityValue<-runDB $ get entityId
    return $ case mEntityValue of
        Just entityValue -> Just (Entity entityId entityValue)
        _ -> Nothing

-- | get the app administrator id
mAppAdministratorId :: Handler (Maybe UserId)
mAppAdministratorId = do
    
    master<-getYesod
    mAppAdministatorEmail <- runDB $ getBy $ UniqueEmail $ appAdministratorEmail $ appSettings master
    return $ case mAppAdministatorEmail of
            Just (Entity _ appAdministatorEmail) -> emailUserId appAdministatorEmail 
            Nothing -> Nothing
    
requireAppAdministratorId :: Handler UserId
requireAppAdministratorId = do
    muid<-mAppAdministratorId
    case muid of
        Just uid -> return uid
        Nothing -> notFound

isAppAdministrator :: Handler AuthResult
isAppAdministrator = do
    currentUserId<-requireAuthId
    muid<-mAppAdministratorId
    if muid == Just currentUserId 
        then return Authorized
        else permissionDeniedI MsgPermissionDenied

{-requireAdminId :: Path -> Handler (UserId, SiteId)
requireAdminId piece = do
    uid<-requireAuthId   
    runDB $ do 
        mSite<- getBy $ UniqueSite piece
        case mSite of
            Nothing -> notFound
            Just (Entity sid _) -> do
                roles <- selectList [RoleType>=.Administrator,RoleUserId==.uid,RoleSiteId==.sid] []
                if (null roles)     
                    then permissionDeniedI MsgPermissionDenied
                    else return (uid,sid)

requireAdmin :: Path -> Handler (User, Site)
requireAdmin piece = do
    (uid, u)<-requireAuthPair
    runDB $ do 
        mSite<- getBy $ UniqueSite piece
        case mSite of
            Nothing -> notFound
            Just (Entity sid s) -> do
                roles <- selectList [RoleType>=.Administrator,RoleUserId==.uid,RoleSiteId==.sid] []
                if (null roles)     
                    then permissionDeniedI MsgPermissionDenied
                    else return (u,s)
-}
instance YesodAuthPersist App

-- This instance is required to use forms. You can modify renderMessage to
-- achieve customized and internationalized form validation messages.
instance RenderMessage App FormMessage where
    renderMessage :: App -> [Lang] -> FormMessage -> Text
    renderMessage _ _ = defaultFormMessage

-- Useful when writing code that is re-usable outside of the Handler context.
-- An example is background jobs that send email.
-- This can also be useful for writing code that works across multiple Yesod applications.
instance HasHttpManager App where
    getHttpManager :: App -> Manager
    getHttpManager = appHttpManager

unsafeHandler :: App -> Handler a -> IO a
unsafeHandler = Unsafe.fakeHandlerGetLogger appLogger

-- Note: Some functionality previously present in the scaffolding has been
-- moved to documentation in the Wiki. Following are some hopefully helpful
-- links:
--
-- https://github.com/yesodweb/yesod/wiki/Sending-email
-- https://github.com/yesodweb/yesod/wiki/Serve-static-files-from-a-separate-domain
-- https://github.com/yesodweb/yesod/wiki/i18n-messages-in-the-scaffolding
