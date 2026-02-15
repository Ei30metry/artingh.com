--------------------------------------------------------------------------------
{-# LANGUAGE OverloadedStrings #-}

import           Data.Monoid (mappend)
import           Hakyll
import           Text.Pandoc
import           Hakyll.Web.Pandoc
import           Hakyll.Core.Metadata
import           Hakyll.Core.Rules
import           Hakyll.Web.Template.Context
import           Data.Time.Format
import           Control.Monad
import qualified Data.Time.Clock as Clock
import qualified Data.Text as T
import qualified Data.Map as M

--------------------------------------------------------------------------------

config :: Configuration
config = defaultConfiguration { destinationDirectory = "docs" }

main :: IO ()
main = hakyllWith config $ do
    match "images/*" $ do
        route   idRoute
        compile copyFileCompiler

    match "documents/*" $ do
        route   idRoute
        compile copyFileCompiler

    match "fonts/*" $ do
        route idRoute
        compile copyFileCompiler

    match "css/*" $ do
        route   idRoute
        compile compressCssCompiler

    match (fromList ["About.org", "Contact.org", "Misc.org", "Works.org"]) $ do
        route   $ setExtension "html"
        compile $ demotingPandocCompiler
            >>= loadAndApplyTemplate "templates/default.html" defaultContext
            >>= relativizeUrls

    -- TODO: Transpos this line with the one blow
    tags <- buildTags "posts/*" (fromCapture "tags/*.html")

    match "posts/*" $ do
        route $ setExtension "html"
        compile $ orgPandocCompiler
            >>= loadAndApplyTemplate "templates/post.html"    (postCtxWithTags tags)
            >>= loadAndApplyTemplate "templates/default.html" (postCtxWithTags tags)
            >>= relativizeUrls

    tagsRules tags $ \tag pat -> do
      let title = "Posts tagged \"" ++ tag ++ "\""
      route idRoute
      compile $ do
        posts <- recentFirst =<< loadAll pat
        let ctx = constField "title" title <>
                  listField "posts" (postCtxWithTags tags) (return posts) <>
                  defaultContext

        makeItem ""
            >>= loadAndApplyTemplate "templates/tag.html" ctx
            >>= loadAndApplyTemplate "templates/default.html" ctx
            >>= relativizeUrls

    create ["archive.html"] $ do
        route idRoute
        compile $ do
            posts <- recentFirst =<< loadAll "posts/*"
            let archiveCtx =
                    listField "posts" postCtx (return posts) <>
                    constField "title" "Posts"               <>
                    defaultContext

            makeItem ""
                >>= loadAndApplyTemplate "templates/archive.html" archiveCtx
                >>= loadAndApplyTemplate "templates/default.html" archiveCtx
                >>= relativizeUrls

    createFeed "feed.xml" renderRss

    createFeed "atom.xml" renderAtom

    match "index.html" $ do
        route idRoute
        compile $ do
            posts <- recentFirst =<< loadAll "posts/*"
            let indexCtx =
                    listField "posts" postCtx (return posts) <>
                    defaultContext

            getResourceBody
                >>= applyAsTemplate indexCtx
                >>= loadAndApplyTemplate "templates/default.html" indexCtx
                >>= relativizeUrls

    match "templates/*" $ compile templateBodyCompiler

--------------------------------------------------------------------------------

demotingPandocCompiler :: Compiler (Item String)
demotingPandocCompiler = fmap (fmap demoteHeaders) pandocCompiler

postCtx :: Context String
postCtx
  = metadataField                <>
    dateField "date" "%B %e, %Y" <>
    titleField "title"           <>

getUpdatedUTC :: (MonadMetadata m, MonadFail m)
              => TimeLocale
              -> Identifier
              -> m Clock.UTCTime
getUpdatedUTC locale id' = do
  metadata <- getMetadata id'
  let tryField k fmt = lookupString k metadata >>= parseTime' fmt
  maybe empty' return $ msum [tryField "updated" fmt | fmt <- formats]
  where
    parseTime' = parseTimeM True locale
    empty'     = fail $ "Hakyll.Web.Template.Context.getUpdatedHTC: " ++
                 "could not parse for " ++
                 show id'
    formats    = [ "%a, %d %b %Y %H:%M:%S %Z"
                 , "%Y-%m-%dT%H:%M:%S%Z"
                 , "%Y-%m-%d %H:%M:%S%Z"
                 , "%Y-%m-%d"
                 , "%B %e, %Y %l:%M %p"
                 , "%B %e, %Y"
                 , "%b %d, %Y" ]

feedCtx :: Context String
feedCtx = updatedField <> postCtx <> bodyField "description"

updatedField :: Context String
updatedField = field "updated" $ \i -> do
  let locale = defaultTimeLocale
  time <- getUpdatedUTC locale $ itemIdentifier i
  return $ formatTime locale "%Y-%m-%dT%H:%M:%SZ" time

postCtxWithTags :: Tags -> Context String
postCtxWithTags tags
  = postCtx <> tagsField "tags" tags

orgPandocCompiler :: Compiler (Item String)
orgPandocCompiler = fmap (fmap demoteHeaders)
                  $ pandocCompilerWithTransform defaultHakyllReaderOptions
                                                defaultHakyllWriterOptions
                                                moveTags

moveTags :: Pandoc -> Pandoc
moveTags (Pandoc (Meta metaMap) blocks) = Pandoc (Meta metaMap') blocks'
  where
    (metaMap', blocks') = go metaMap blocks
    go metaMap [] = (metaMap, [])
    go metaMap (b@(RawBlock (Format "org") text) : blocks)
      | Just rawTags <- T.stripPrefix "#+FILETAGS: " text
      = let
          tags = filter (not . T.null) $ T.splitOn ":" rawTags
        in
          (M.insert "tags" (MetaList (map MetaString tags)) metaMap, blocks)
      | otherwise
      = go metaMap blocks
    go metaMap (_ : blocks) = (metaMap, blocks)


feedConfiguration :: FeedConfiguration
feedConfiguration
  = FeedConfiguration
    { feedTitle       = "Ei30metry's blog" -- TODO: Could use a better name
    , feedDescription = "Haskell, PLT, and random rants"
    , feedAuthorName  = "Artin Ghasivand"
    , feedAuthorEmail = "ghasivand.artin@gmail.com"
    , feedRoot        = "https://artingh.com"
    }

type RenderingFunction =  FeedConfiguration
                       -> Context String
                       -> [Item String]
                       -> Compiler (Item String)

createFeed :: Identifier -> RenderingFunction -> Rules ()
createFeed name renderingFunction = create [name] $ do
  route idRoute
  compile $ do
    posts <- fmap (take 10) . recentFirst =<<
      loadAllSnapshots "posts/*" "content"
    renderingFunction feedConfiguration feedCtx posts


-- buildPageContextFromPandocMeta :: Meta -> Context String
-- buildPageContextFromPandocMeta (Meta metaMap)
--   = undefined -- fold emptyContext M.toList metaMap

pandocMetaToHakyllMetaData = undefined
