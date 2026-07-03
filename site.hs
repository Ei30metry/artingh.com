{-# LANGUAGE OverloadedStrings #-}

import           Hakyll
import           Text.Pandoc
import           Data.Time.Format
import           System.FilePath (takeDirectory, takeBaseName, (</>))
import qualified Data.Map as M
import qualified Data.Text as T

--------------------------------------------------------------------------------

config :: Configuration
config = defaultConfiguration { destinationDirectory = "docs" }

main :: IO ()
main = hakyllWith config $ do
    match "images/*"     $ route idRoute >> compile copyFileCompiler
    match "documents/*"  $ route idRoute >> compile copyFileCompiler
    match "fonts/*"      $ route idRoute >> compile copyFileCompiler
    match "css/*"        $ route idRoute >> compile compressCssCompiler

    match (fromList ["About.org", "Contact.org", "Misc.org", "Works.org"]) $ do
        route   $ setExtension "html"
        compile $ pandocCompiler
            >>= loadAndApplyTemplate "templates/default.html" defaultContext
            >>= relativizeUrls

    tags <- buildTagsWith orgMetadataProvider "posts/*.org" (fromCapture "tags/*")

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

    match "posts/*.org" $ do
        route cleanRoute
        compile $ do
            let context = postCtxWithTags tags
            pandocCompiler
                >>= saveSnapshot "content"
                >>= loadAndApplyTemplate "templates/post.html" context
                >>= loadAndApplyTemplate "templates/default.html" context
                >>= relativizeUrls

    create ["archive.html"] $ do
        route idRoute
        compile $ do
            posts <- recentFirst =<< loadAll "posts/*.org"
            let archiveCtx =
                    listField "posts" postCtx (return posts) <>
                    constField "title" "Posts"               <>
                    defaultContext

            makeItem ""
                >>= loadAndApplyTemplate "templates/archive.html" archiveCtx
                >>= loadAndApplyTemplate "templates/default.html" archiveCtx
                >>= relativizeUrls

    create ["feed.xml"] $ do
        route idRoute
        compile $ do
            posts <- fmap (take 10) . recentFirst =<< loadAllSnapshots "posts/*.org" "content"
            renderRss feedConfiguration feedCtx posts

    create ["atom.xml"] $ do
        route idRoute
        compile $ do
            posts <- fmap (take 10) . recentFirst =<< loadAllSnapshots "posts/*.org" "content"
            renderAtom feedConfiguration feedCtx posts

    match "index.html" $ do
        route idRoute
        compile $ do
            posts <- recentFirst =<< loadAll "posts/*.org"
            let indexCtx =
                    listField "posts" postCtx (return posts) <>
                    defaultContext

            getResourceBody
                >>= applyAsTemplate indexCtx
                >>= loadAndApplyTemplate "templates/default.html" indexCtx
                >>= relativizeUrls

    match "templates/*" $ compile templateBodyCompiler

--------------------------------------------------------------------------------

-- Have a look at !700 #780.
orgMetadataProvider :: Identifier -> Compiler Metadata
orgMetadataProvider id' = do
    body <- getResourceBody
    let (Meta metaMap) = itemBody . runPure' $ readOrg def (T.pack $ itemBody body)
    return $ M.fromList $ map extractMeta (M.toList metaMap)
  where
    runPure' = either (error . show) id
    extractMeta (k, v) = (T.unpack k, stringifyMeta v)

    stringifyMeta (MetaInlines inlines) = T.unpack $ runPure' $ writeMarkdown def (Pandoc mempty [Plain inlines])
    stringifyMeta (MetaBlocks blocks)   = T.unpack $ runPure' $ writeMarkdown def (Pandoc mempty blocks)
    stringifyMeta (MetaString str)      = str
    stringifyMeta _                     = ""

-- | Generates clean URLs (e.g., posts/my-post.org -> posts/my-post/index.html)
cleanRoute :: Routes
cleanRoute = customRoute createIndexRoute
  where
    createIndexRoute ident =
        takeDirectory p </> takeBaseName p </> "index.html"
        where p = toFilePath ident

postCtx :: Context String
postCtx =
    dateField "date" "%Y-%m-%d" <>
    defaultContext

postCtxWithTags :: Tags -> Context String
postCtxWithTags tags =
    tagsField "tags" tags <>
    postCtx

feedCtx :: Context String
feedCtx = postCtx <> bodyField "description"

feedConfiguration :: FeedConfiguration
feedConfiguration = FeedConfiguration
    { feedTitle       = "Ei30metry's blog"
    , feedDescription = "Haskell, PLT, and random rants"
    , feedAuthorName  = "Artin Ghasivand"
    , feedAuthorEmail = "ghasivand.artin@gmail.com"
    , feedRoot        = "https://artingh.com"
    }
