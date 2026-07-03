{-# LANGUAGE TupleSections #-}
{-# LANGUAGE OverloadedStrings #-}

import           Hakyll
import           Text.Pandoc
import           Data.Time.Format
import           System.FilePath (takeDirectory, takeBaseName, (</>))
import           Control.Monad.Error.Class (throwError)
import qualified Data.Map as M
import qualified Data.Text as T
import qualified Data.Text.IO as TIO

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

    tags <- buildTagsWith orgTagRulesProvider "posts/*.org" (fromCapture "tags/*")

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
            let context = orgContext <> postCtxWithTags tags <> defaultContext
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
orgTagRulesProvider :: Identifier -> Rules [String]
orgTagRulesProvider id' = preprocess $ do
    content <- TIO.readFile (toFilePath id')
    let (Pandoc (Meta metaMap) _) = either (error . show) id . runPure $ readOrg def content
    case M.lookup "tags" metaMap of
        Just metaVal -> return $ extractTags metaVal
        Nothing      -> return []

extractTags :: MetaValue -> [String]
extractTags (MetaString str)      = parseTags (T.unpack str)
extractTags (MetaInlines inlines) =
    let
      md  = writeMarkdown def (Pandoc mempty [Plain inlines])
      raw = either (const "") T.unpack (runPure md)
    in parseTags raw
extractTags _ = []

parseTags :: String -> [String]
parseTags = words . map (\c -> if c == ',' then ' ' else c)

orgContext :: Context String
orgContext = Context $ \key _ item -> do
    let bodyStr = itemBody item
        (Pandoc (Meta metaMap) _) = either (error . show) id . runPure $ readOrg def (T.pack bodyStr)
    case M.lookup (T.pack key) metaMap of
        Just val -> return $ StringField (stringifyMeta val)
        Nothing  -> fail $ "Key '" ++ key ++ "' not found in Org metadata."
  where
    stringifyMeta :: MetaValue -> String
    stringifyMeta (MetaString str)      = T.unpack str
    stringifyMeta (MetaInlines inlines) =
        either (const "") T.unpack . runPure $ writeMarkdown def (Pandoc mempty [Plain inlines])
    stringifyMeta (MetaBlocks blocks)   =
        either (const "") T.unpack . runPure $ writeMarkdown def (Pandoc mempty blocks)
    stringifyMeta _ = ""

-- -- Add this function to your site.hs:
-- orgDateField :: String -> String -> Context String
-- orgDateField key format = field key $ \item -> do
--     let bodyStr = itemBody item
--         (Pandoc (Meta metaMap) _) = either (error . show) id . runPure $ readOrg def (T.pack bodyStr)
--     case M.lookup ("date") metaMap of
--         Just val -> return $ StringField (stringifyMeta val) -- You should already have stringifyMeta defined
--         Nothing  -> fail $ "No date found in " ++ show (itemIdentifier item)

cleanRoute :: Routes
cleanRoute = customRoute createIndexRoute
  where
    createIndexRoute ident =
      let p = toFilePath ident in takeDirectory p </> takeBaseName p </> "index.html"

postCtx :: Context String
postCtx =
  orgContext <>
  -- orgDateField "date" "%Y-%m-%d" <>
  defaultContext

postCtxWithTags :: Tags -> Context String
postCtxWithTags tags =
  orgContext <>
  tagsField "tags" tags <>
  defaultContext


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
