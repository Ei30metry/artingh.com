{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

import Data.Text (pack, unpack)
import Hakyll
import System.FilePath (takeDirectory, takeBaseName, (</>), takeFileName, takeExtension, normalise)
import Text.Pandoc
import Text.Pandoc.Options
import Text.Pandoc.Walk
import Text.Regex
import Control.Monad.Error.Class
import Data.Maybe (isJust)
import Text.Pandoc.Builder (setMeta)

main :: IO ()
main = hakyllWith config $ do
  match "images/*"     $ route idRoute >> compile copyFileCompiler
  match "documents/*"  $ route idRoute >> compile copyFileCompiler
  match "fonts/*"      $ route idRoute >> compile copyFileCompiler
  match "css/*"        $ route idRoute >> compile compressCssCompiler
  match "csl/*.csl"    $ compile cslCompiler
  match "bib/*.bib"    $ compile biblioCompiler

  tags <- buildTags "posts/*.org" (fromCapture "tags/*")

  match ".nojekyll" $ route idRoute >> compile copyFileCompiler
  match "CNAME"     $ route idRoute >> compile copyFileCompiler

  match (fromList ["about.org", "contact.org", "misc.org", "works.org"]) $ do
    route   $ setExtension "html"
    compile $ dPandocCompiler
      >>= loadAndApplyTemplate "templates/default.html" defaultContext
      >>= relativizeUrls

  tagsRules tags $ \tag pat -> do
    let title = "Posts tagged \"" ++ tag ++ "\""
    route (setExtension "html")
    compile $ do
      posts <- recentFirst =<< loadAll pat
      let ctx = constField "title" title <>
                listField "posts" (postCtxWithTags tags) (pure posts) <>
                defaultContext
      makeItem ""
        >>= loadAndApplyTemplate "templates/tag.html" ctx
        >>= loadAndApplyTemplate "templates/default.html" ctx
        >>= relativizeUrls

  match "posts/*.org" $ do
    route cleanRoute
    compile $ do
      ident <- getUnderlying
      toc   <- getMetadataField ident "toc"

      csl   <- load "csl/acm-sig-proceedings.csl"
      bib   <- load "bib/references.bib"
      doc0  <- getResourceBody >>= readPandocWith citeReaderOptions
      cited <- processPandocBiblio csl bib
                (fmap (setMeta "link-citations" True) doc0)
      doc <- traverse (resolveOrgLinks ident) cited

      tocItem <- case toc of
        Nothing -> makeItem ""
        Just _  -> either (throwError . (: []) . show)
                          (\o -> pure (writePandocWith o doc))
                          tocWriterOptions
      _ <- saveSnapshot "toc" tocItem

      let bodyOpts = myWriterOptions { writerNumberSections = isJust toc }
          body     = fmap demoteHeaders (writePandocWith bodyOpts doc)

      pure body
        >>= saveSnapshot "content"
        >>= loadAndApplyTemplate "templates/post.html" (postCtxWithTags tags)
        >>= loadAndApplyTemplate "templates/default.html" (postCtxWithTags tags)
        >>= relativizeUrls

  create ["archive.html"] $ do
    route idRoute
    compile $ do
      posts <- recentFirst =<< loadAll "posts/*.org"
      let archiveCtx =
            listField "posts" postCtx (pure posts) <>
            field "all_tags" (\_ -> renderTagList tags) <>
            constField "title" "Posts"            <>
            defaultContext
      makeItem ""
        >>= loadAndApplyTemplate "templates/archive.html" archiveCtx
        >>= loadAndApplyTemplate "templates/default.html" archiveCtx
        >>= relativizeUrls

  let feedCtx' = feedCtx tags

  create ["feed.xml"] $ do
    route idRoute
    compile $ do
        posts <- fmap (take 10) . recentFirst =<< loadAllSnapshots "posts/*.org" "content"
        renderRss feedConfiguration feedCtx' posts

  create ["atom.xml"] $ do
    route idRoute
    compile $ do
        posts <- fmap (take 10) . recentFirst =<< loadAllSnapshots "posts/*.org" "content"
        renderAtom feedConfiguration feedCtx' posts

  match "index.html" $ do
    route idRoute
    compile $ do
      posts <- recentFirst =<< loadAll "posts/*.org"
      let indexCtx = listField "posts" (postCtxWithTags tags) (pure posts) <>
                     defaultContext
      getResourceBody
        >>= applyAsTemplate indexCtx
        >>= loadAndApplyTemplate "templates/default.html" indexCtx
        >>= relativizeUrls

  match "templates/*" $ compile templateBodyCompiler

--------------------------------------------------------------------------------

dPandocCompiler :: Compiler (Item String)
dPandocCompiler = fmap demoteHeaders <$> pandocCompiler

dPandocCompilerWith :: ReaderOptions -> WriterOptions -> Compiler (Item String)
dPandocCompilerWith ropts wopts = fmap demoteHeaders <$> pandocCompilerWith ropts wopts

convertOrgLinks :: Pandoc -> Pandoc
convertOrgLinks = walk $ \case
    Link attr inline (url, title) -> Link attr inline (pack (orgRegex (unpack url)), title)
    inline                        -> inline
  where
    orgRegex :: String -> String
    orgRegex str = subRegex (mkRegex "^(.*?)\\.org$") str "\\1.html"

postCtx :: Context String
postCtx =
    dateField "date" "%Y-%m-%d" <>
    defaultContext

feedCtx :: Tags -> Context String
feedCtx tags = postCtxWithTags tags <> bodyField "description"

postCtxWithTags :: Tags -> Context String
postCtxWithTags tags =
  tocCtx <>
  tagsField "tags" tags <>
  postCtx

feedConfiguration :: FeedConfiguration
feedConfiguration = FeedConfiguration
    { feedTitle       = "Ei30metry's blog"
    , feedDescription = "Haskell, PLT, and random rants"
    , feedAuthorName  = "Artin Ghasivand"
    , feedAuthorEmail = "ghasivand.artin@gmail.com"
    , feedRoot        = "https://artingh.com"
    }

cleanRoute :: Routes
cleanRoute = customRoute createIndexRoute
  where
    createIndexRoute ident =
      let p = toFilePath ident in takeDirectory p </> takeBaseName p </> "index.html"

resolveOrgLinks :: Identifier -> Pandoc -> Compiler Pandoc
resolveOrgLinks source = walkM $ \case
  Link attr label (url, title)
    | not (isExternal (unpack url)), takeExtension path == ".org" -> do
        let target = fromFilePath $
              normalise (takeDirectory (toFilePath source) </> path)
        getRoute target >>= \case
          Nothing -> fail ("Broken link to " ++ path ++ " in " ++ toFilePath source)
          Just r  -> pure (Link attr label (pack (toUrl r ++ anchor), title))
    where
      (path, anchor) = break (== '#') (unpack url)
  inline -> pure inline

myWriterOptions :: WriterOptions
myWriterOptions = defaultHakyllWriterOptions { writerHTMLMathMethod = MathJax "" }

-- Reader options with citation parsing switched on.
citeReaderOptions :: ReaderOptions
citeReaderOptions = defaultHakyllReaderOptions
  { readerExtensions =
      enableExtension Ext_citations (readerExtensions defaultHakyllReaderOptions) }

config :: Configuration
config
  = defaultConfiguration { destinationDirectory = "docs"
                         , ignoreFile = ignoreFile'}
  where
    ignoreFile' path
      | takeFileName path `elem` [".nojekyll", "CNAME"]
      = False

      | otherwise
      = ignoreFile defaultConfiguration path

tocWriterOptions :: Either PandocError WriterOptions
tocWriterOptions = do
  tempRes <- runPure . runWithDefaultPartials $
               compileTemplate "" "$if(toc)$$toc$$endif$"
  case tempRes of
    Left err   -> Left (PandocTemplateError (pack err))
    Right temp ->
      pure defaultHakyllWriterOptions
        { writerTableOfContents = True
        , writerNumberSections  = True
        , writerTOCDepth        = 3
        , writerTemplate        = Just temp
        }

tocCtx :: Context String
tocCtx = field "tocHtml" $ \item -> do
  t <- loadSnapshotBody (itemIdentifier item) "toc"
  if null t then noResult "no toc" else pure t
