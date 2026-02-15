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

    match "posts/*" $ do
        route tempRoute
        route $ customRoute (\i -> ".." </> "_temp" </> toFilePath i)
        compile $ orgPandocCompiler >>= fromOrgCompiler >>= relativizeUrls

    tags <- buildTags "_temp/posts/*.org" (fromCapture "tags/*")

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
    match blogPattern $ do
      route cleanRouteFromTemp
      compile $ do
          let
              context =  blogContext tags
                      <> defaultContext
          demotingPandocCompiler
              >>= applyTemplets [Blog] context
              >>= saveSnapshot "contents"
              >>= applyTemplets [Layout] context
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

tempRoute :: Routes
tempRoute = customRoute tempRoute'
  where
    tempRoute i = ".." </> "_temp" </> takeDirectory p </> takeFileName p
        where p = toFilePath i

cleanRouteFromTemp :: Routes
cleanRouteFromTemp = customRoute createIndexRoute
  where
    createIndexRoute ident =
        (joinPath . tail . tail . splitDirectories . takeDirectory) p
            </> (toUrlString . takeBaseName) p
            </> "index.html"
        where p = toFilePath ident

cleanRoute :: Routes
cleanRoute = customRoute createIndexRoute
  where
    createIndexRoute ident =
        takeDirectory p </> takeBaseName p </> "index.html"
        where p = toFilePath ident

demotingPandocCompiler :: Compiler (Item String)
demotingPandocCompiler = fmap (fmap demoteHeaders) pandocCompiler

postCtx :: Context String
postCtx
  = metadataField                <>
    titleField "title"           <>

feedCtx :: Context String
feedCtx = postCtx <> bodyField "description"

postCtxWithTags :: Tags -> Context String
postCtxWithTags tags
  = postCtx <> tagsField "tags" tags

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


fromOrgCompiler :: Item String -> Compiler (Item String)
fromOrgCompiler = pure . fmap (\s -> (metadatasToStr . orgMetadatas) s ++ s)

orgMetadatas :: String -> [String]
orgMetadatas = map (format . lower . clean) . takeWhile (/= "") . lines
  where
    clean = concat . splitOn ">" . concat . splitOn "#+" . concat . splitOn "<"
    lower s = (map toLower . takeWhile (/= ':')) s ++ dropWhile (/= ':') s

    -- | Custom format every metadata.
    format xs@('d' : 'a' : 't' : 'e' : _) = take 16 xs  -- drop weekday str. 2018-05-03 Thu -> 2018-05-03
    format a                              = a

metadatasToStr :: [String] -> String
metadatasToStr = ("----------\n" ++) . (++ "----------\n") . unlines
