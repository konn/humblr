{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE CPP #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE ImpredicativeTypes #-}
{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE MonoLocalBinds #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE RequiredTypeArguments #-}
{-# LANGUAGE StandaloneKindSignatures #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeData #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UnliftedDatatypes #-}
{-# LANGUAGE ViewPatterns #-}
{-# LANGUAGE NoFieldSelectors #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Humblr.Frontend.Types (
  Model (..),
  initialModel,
  entrypointId,
  Mode (..),
  isAdminMode,
  Modal (..),
  ShareInfo (..),
  NativeShareInfo (..),
  nativeShareInfo,
  BlobURLs (..),
  EditedAttachment (..),
  ImageUrl (..),
  ImageSize (..),
  attachmentUrl,
  fromAttachment,
  fromEditedAttachment,
  ElementId (..),
  TopPage (..),
  AdminPage (..),
  ErrorPage (..),
  ErrorMessage (..),
  ArticleFragment (..),
  EditViewState (..),
  EditedArticle (..),
  NewArticle (..),
  TagArticles (..),
  toArticleEdition,
  toArticleUpdate,
  toArticleSeed,
  resouceUrl,
  Action (..),
  ArticleSeed (..),
  AsRoute,
  callApi,
  api,
  module Humblr.Types,
  adminAPI,
  newTagInputId,
  slugFieldId,
  articleBodyFieldId,
  shareAreaId,
  fileInputId,
) where

import Control.Arrow ((&&&))
import Control.Lens
import Control.Monad (forM)
import Control.Monad.IO.Class (MonadIO (..))
import Data.Aeson (FromJSON (..), ToJSON (..), withObject, (.:))
import Data.Aeson qualified as Aeson
import Data.Aeson.Types (Parser)
import Data.ByteString qualified as BS
import Data.Foldable qualified as F
import Data.Generics.Labels ()
import Data.Kind (Type)
import Data.Map.Ordered.Strict (OMap)
import Data.Map.Ordered.Strict qualified as OM
import Data.Proxy (Proxy (..))
import Data.Semigroup (First (..))
import Data.Sequence (Seq)
import Data.Sequence qualified as Seq
import Data.String (IsString)
import Data.Text qualified as T
import Data.Time (UTCTime)
import GHC.Generics (Generic)
import GHC.Wasm.Object.Builtins hiding (inject)
import GHC.Wasm.Web.Generated.Response (ResponseClass)
import GHC.Wasm.Web.Generated.Response qualified as Resp
import GHC.Wasm.Web.ReadableStream (fromReadableStream)
import Humblr.Types
import Miso hiding (Image)
import Miso qualified
import Miso.String (MisoString, fromMisoString, toMisoString)
import Servant.API hiding (URI)
import Servant.API.Cloudflare ()
import Servant.Auth.Client (Token (..))
import Servant.Client.Core
import Servant.Client.FetchAPI
import Servant.Client.Generic (genericClient)
import Servant.Miso.Router (RouteT)
import Streaming.ByteString qualified as Q

initialModel :: Model
initialModel =
  Model
    { mode = Idle
    , errorMessage = Nothing
    , modal = Nothing
    }

entrypointId :: MisoString
entrypointId = "app"

data ErrorMessage = MkErrorMessage {title, message :: MisoString}
  deriving (Show, Eq, Generic)

data PageOptions = PageOptions
  { title :: !T.Text
  , siteName :: !T.Text
  , topPage :: !T.Text
  }
  deriving (Show, Eq, Ord, Generic)

data Mode
  = TopPage !TopPage
  | ArticlePage !Article
  | TagArticles !TagArticles
  | AdminPage !AdminPage
  | EditingArticle !EditedArticle
  | CreatingArticle !NewArticle
  | ErrorPage !ErrorPage
  | Idle
  deriving (Show, Generic, Eq)

isAdminMode :: Mode -> Bool
isAdminMode TopPage {} = False
isAdminMode ArticlePage {} = False
isAdminMode TagArticles {} = False
isAdminMode AdminPage {} = True
isAdminMode EditingArticle {} = True
isAdminMode CreatingArticle {} = True
isAdminMode ErrorPage {} = False
isAdminMode Idle = False

data TagArticles = MkTagArticles
  { tag :: !T.Text
  , articles :: {-# UNPACK #-} !(Paged Article)
  }
  deriving (Show, Generic, Eq)

data NewArticle = MkNewArticle
  { slug :: !MisoString
  , fragment :: !ArticleFragment
  , viewState :: !EditViewState
  , dummyDate :: !UTCTime
  }
  deriving (Show, Generic, Eq)

data ArticleFragment = ArticleFragment
  { body :: !MisoString
  , tags :: !(Seq MisoString)
  , newTag :: !MisoString
  , blobURLs :: !BlobURLs
  }
  deriving (Show, Eq, Generic)

toArticleUpdate :: MisoString -> ArticleFragment -> IO ArticleUpdate
toArticleUpdate slug ArticleFragment {..} = do
  attachments <- toAttachments slug blobURLs

  pure ArticleUpdate {tags = map fromMisoString $ F.toList tags, createdAt = Nothing, updatedAt = Nothing, body = fromMisoString body, ..}

toAttachments :: MisoString -> BlobURLs -> IO [Attachment]
#ifdef wasm32_HOST_ARCH
toAttachments slug blobURLs =
  forM (F.toList blobURLs.urls) \EditedAttachment {url = origUrl, ..} -> do
    url :: T.Text <- case origUrl of
      TempImg url -> do
        blob <- liftIO $ await =<< js_fetch (fromText $ fromMisoString url)
        src <-
          liftIO $
            nullable (pure mempty) (Q.toStrict_ . fromReadableStream)
              =<< Resp.js_get_body blob
        let size = fromIntegral $ BS.length src
        newUri <- callApi $ adminAPI.postImage (fromMisoString slug) name ctype src size
        pure newUri
      FixedImg url -> pure $ fromMisoString url
    pure Attachment {..}
#else
toAttachments _ blobURLs =
  forM (F.toList blobURLs.urls) \EditedAttachment {url = origUrl, ..} ->
    case origUrl of
      TempImg _ -> fail "Temporary image uploads require the WASM frontend"
      FixedImg url -> pure Attachment {url = fromMisoString url, ..}
#endif

toArticleSeed :: MisoString -> ArticleFragment -> IO ArticleSeed
toArticleSeed slug ArticleFragment {..} = do
  attachments <- toAttachments slug blobURLs
  pure ArticleSeed {tags = map fromMisoString $ F.toList tags, updatedAt = Nothing, createdAt = Nothing, body = fromMisoString body, slug = fromMisoString slug, ..}

toArticleEdition :: Article -> ArticleFragment
toArticleEdition Article {..} =
  ArticleFragment
    { newTag = ""
    , tags = Seq.fromList $ map toMisoString tags
    , blobURLs = BlobURLs $ OM.fromList $ map ((.name) &&& fromAttachment) attachments
    , body = toMisoString body
    , ..
    }

data EditedArticle = EditedArticle
  { original :: !Article
  , edition :: !ArticleFragment
  , viewState :: !EditViewState
  }
  deriving (Show, Eq, Generic)

data EditedAttachment = EditedAttachment
  { url :: !ImageUrl
  , ctype :: !ImageType
  , name :: !T.Text
  }
  deriving (Show, Eq, Generic)

fromEditedAttachment :: EditedAttachment -> Attachment
fromEditedAttachment EditedAttachment {..} = Attachment {url = fromMisoString unUrl, ..}
  where
    unUrl = case url of
      TempImg u -> u
      FixedImg u -> u

fromAttachment :: Attachment -> EditedAttachment
fromAttachment Attachment {..} = EditedAttachment {url = FixedImg $ toMisoString url, ..}

data ImageUrl
  = TempImg !MisoString
  | FixedImg !MisoString
  deriving (Show, Eq, Generic)

attachmentUrl :: ImageSize -> ImageUrl -> MisoString
attachmentUrl sz = \case
  TempImg url -> url
  FixedImg url -> toMisoString $ resouceUrl sz $ fromMisoString url

resouceUrl :: ImageSize -> T.Text -> T.Text
resouceUrl sz name = "/" <> toUrlPiece (imageLink sz $ T.splitOn "/" name)

data EditViewState = Edit | Preview
  deriving (Show, Eq, Generic)

newtype TopPage = MkTopPage {articles :: Paged Article}
  deriving (Show, Generic, Eq)

newtype AdminPage = MkAdminPage {articles :: Paged Article}
  deriving (Show, Generic, Eq)

data ErrorPage = MkErrorPage
  { title :: !MisoString
  , message :: !MisoString
  }
  deriving (Show, Generic, Eq)

data Model = Model
  { mode :: !Mode
  , errorMessage :: !(Maybe ErrorMessage)
  , modal :: !(Maybe Modal)
  }
  deriving (Show, Generic, Eq)

data ShareInfo = ShareInfo {url :: !MisoString, title :: !T.Text, text :: !T.Text}
  deriving (Show, Generic, Eq)
  deriving anyclass (Miso.ToJSVal)

instance ToJSON ShareInfo where
  toJSON ShareInfo {..} =
    Aeson.object
      [ "url" Aeson..= (fromMisoString url :: T.Text)
      , "title" Aeson..= title
      , "text" Aeson..= text
      ]

instance FromJSON ShareInfo where
  parseJSON = withObject "ShareInfo" \o ->
    ShareInfo
      <$> (toMisoString <$> (o .: "url" :: Parser T.Text))
      <*> o .: "title"
      <*> o .: "text"

{- | The payload we actually hand to @navigator.share@.

See Note [Sharing the text and the URL as a single string].
-}
data NativeShareInfo = NativeShareInfo {title :: !T.Text, text :: !T.Text}
  deriving (Show, Generic, Eq)
  deriving anyclass (Miso.ToJSVal)

{- | Flattens a 'ShareInfo' into the payload for @navigator.share@.

Note [Sharing the text and the URL as a single string]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
WebKit turns the @text@ and @url@ members of a @ShareData@ into two
/separate/ items of the iOS share sheet (an @NSString@ and an @NSURL@).
Some share extensions, notably X's, take the URL item only and silently drop
the text one, so the body of the article never reaches the composer.

Putting everything into a single @text@ member --- and passing no @url@
member at all --- leaves the share sheet with exactly one item, which every
target keeps.  Chrome on Android concatenates both members in the very same
way, so nothing is lost by doing it ourselves.  Note that the URL must be
absolute here: only the @url@ member is resolved against the document.
-}
nativeShareInfo :: ShareInfo -> NativeShareInfo
nativeShareInfo info =
  NativeShareInfo
    { title = info.title
    , text = info.text <> "\n" <> fromMisoString info.url
    }

data Modal = Share !ShareInfo
  deriving (Show, Generic, Eq)

{- Note [Naming convention]

- `Open*` means "Start opening page * by retrieving data from the server."
- `Show*` means "Show page * with the given data."
- `NewArticle` never fails, so there is no `Open` or `Show` variant.
-}
data Action
  = ChangeUrl !URI
  | HandleUrl !URI
  | StartWithUrl !URI
  | OpenTopPage !(Maybe Word)
  | ShowTopPage !TopPage
  | OpenArticle !T.Text
  | ShowArticle !Article
  | OpenAdminPage !(Maybe Word)
  | ShowAdminPage !AdminPage
  | OpenNewArticle
  | ShowNewArticle !UTCTime
  | CreateNewArticle
  | OpenEditArticle !T.Text
  | ShowEditArticle !Article
  | SwitchEditViewState !EditViewState
  | SetEditingArticleContent !MisoString
  | DeleteEditingTag !MisoString
  | AddEditingTag
  | SetNewTagName !MisoString
  | SaveEditingArticle
  | OpenTagArticles !T.Text !(Maybe Word)
  | ShowTagArticles !T.Text !(Paged Article)
  | SetEditedSlug !MisoString
  | ShowErrorNotification !ErrorMessage !(Maybe Mode)
  | DismissError
  | ShowErrorPage !MisoString !MisoString
  | NoOp
  | SetFieldValue !MisoString !MisoString
  | ShareArticle !Article
  | ShowModal !Modal
  | DismissModal
  | CopyValueById !MisoString
  | DeleteArticle !MisoString
  | FileChanged !ElementId
  | AddBlobURLs !BlobURLs
  | RemoveBlobURL !ImageUrl
  deriving (Show, Generic)

newtype ElementId = ElementId {runElementId :: MisoString}
  deriving (Show, Eq, Ord, Generic)
  deriving newtype (IsString)

instance (HasClient m ep) => HasClient m (Image :> ep) where
  type Client m (Image :> ep) = ImageType -> BS.ByteString -> Client m ep
  hoistClientMonad pm _ f cl = \a b ->
    hoistClientMonad pm (Proxy :: Proxy ep) f (cl a b)
  clientWithRoute pm _ req ct bs =
    clientWithRoute pm (Proxy :: Proxy ep) $
      setRequestBody
        (RequestBodyBS bs)
        (imageCType ct)
        req

api :: RestApi (AsClientT (FetchT IO))
api = (genericClient @RootAPI).apiRoutes

adminAPI :: AdminAPI (AsClientT (FetchT IO))
adminAPI = api.adminAPI (CloudflareToken Nothing)

type AsRoute :: Type -> Type
data AsRoute a

instance GenericMode (AsRoute a) where
  type AsRoute a :- xs = RouteT xs a

callApi :: FetchT IO a -> IO a
#ifdef wasm32_HOST_ARCH
callApi act = do
  origin <- T.unpack . toText <$> js_location_origin
  baseUrl <- parseBaseUrl origin
  runFetch baseUrl act
#else
callApi _ = fail "The legacy FetchT client is only available in the WASM frontend"
#endif

newTagInputId :: MisoString
newTagInputId = "new-tag-input"

slugFieldId :: MisoString
slugFieldId = "new-slug-id"

articleBodyFieldId :: MisoString
articleBodyFieldId = "article-body-field"

shareAreaId :: MisoString
shareAreaId = "share-message"

fileInputId :: MisoString
fileInputId = "article-file-input"

newtype BlobURLs = BlobURLs {urls :: OMap T.Text EditedAttachment}
  deriving (Show, Eq, Generic)
  deriving (Semigroup) via OM.Bias OM.R (OMap T.Text (First EditedAttachment))

instance Monoid BlobURLs where
  mempty = BlobURLs OM.empty

foreign import javascript safe "fetch($1)"
  js_fetch ::
    USVString ->
    IO (Promise ResponseClass)

foreign import javascript unsafe "window.location.origin"
  js_location_origin :: IO USVString
