{-# LANGUAGE DeriveGeneric #-}
module Logic.Ingest where

import qualified Data.ByteString as BS
import Data.Char (isSpace)
import Data.List (find, foldl', transpose)
import Data.Maybe (fromMaybe, isJust, listToMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO

import GHC.Generics (Generic)

import Data.Aeson (FromJSON, eitherDecodeStrict)

import Text.HTML.TagSoup (Tag (..), parseTags)
import Text.Read (readMaybe)


-- | Toggle whether unique source cards from the turn's right-hand corroboration
-- sidebar (data-container-id="rhs-col") are appended as a "#### Sources" list.
includeCitedSources :: Bool
includeCitedSources = True


data CaptureFrame = CaptureFrame
  { sessionId :: Text
  , ts :: Text
  , kind :: Text -- "wire" | "dom_snapshot"
  , url :: Maybe Text
  , body :: Maybe Text
  }
  deriving (Show, Generic)

instance FromJSON CaptureFrame


data TurnRole
  = UserTurn
  | AssistantTurn
  deriving (Eq, Show)

data Turn = Turn
  { turnRole :: TurnRole
  , turnTimestamp :: Text
  , turnMarkdown :: Text
  }
  deriving (Eq, Show)

-- | Intermediate representation of a single [data-scope-id="turn"] exchange.
data CapturedTurn = CapturedTurn
  { ctId :: Maybe Text
  , ctTimestamp :: Text
  , ctUser :: Maybe Text
  , ctAssistant :: Maybe Text
  }
  deriving (Eq, Show)

data HtmlNode
  = HtmlElem Text [(Text, Text)] [HtmlNode]
  | HtmlText Text
  deriving (Eq, Show)

type OpenFrame = (Text, [(Text, Text)], [HtmlNode])


process :: FilePath -> FilePath -> IO ()
process source target = do
  raw <- BS.readFile source
  let rawLines = filter (not . BS.null) (BS.split 10 raw)
      frames = mapMaybe (either (const Nothing) Just . eitherDecodeStrict) rawLines
      turns = extractConversation frames
      mdDoc = renderDocimpMarkdown frames turns
  putStrLn $ "@[process] frames: " <> show (length frames)
  TIO.writeFile target mdDoc
  putStrLn $ "@[process] # turns: " <> show (length turns)


-- | Prefer hydrated DOM snapshots (reconciling incremental snapshots); fall back
-- to wire frames only when no DOM turns could be recovered.
extractConversation :: [CaptureFrame] -> [Turn]
extractConversation frames =
  let snapshots = [f | f <- frames, kind f == "dom_snapshot"]
      wireFrames = [f | f <- frames, kind f == "wire"]
      mergedCaptures = mergeSnapshotTurns (map parseSnapshotCapturedTurns snapshots)
      domTurns = concatMap capturedTurnToTurns mergedCaptures
   in if not (null domTurns)
        then domTurns
        else concatMap parseWireFrame wireFrames


-- | Parse a single DOM snapshot frame into flat User/Assistant turns.
parseSnapshotHtml :: CaptureFrame -> [Turn]
parseSnapshotHtml = concatMap capturedTurnToTurns . parseSnapshotCapturedTurns


parseSnapshotCapturedTurns :: CaptureFrame -> [CapturedTurn]
parseSnapshotCapturedTurns frame =
  case frame.body of
    Nothing -> []
    Just html ->
      let tree = buildHtmlTree (parseTags html)
       in extractTurnsFromTree frame.ts tree


capturedTurnToTurns :: CapturedTurn -> [Turn]
capturedTurnToTurns ct =
  let uTurn =
        case ct.ctUser of
          Just u | not (T.null (T.strip u)) -> [Turn UserTurn ct.ctTimestamp (T.strip u)]
          _ -> []
      aTurn =
        case ct.ctAssistant of
          Just a | not (T.null (T.strip a)) -> [Turn AssistantTurn ct.ctTimestamp (T.strip a)]
          _ -> []
   in uTurn <> aTurn


-- | Fallback parser for raw /async/folif frames when no DOM snapshot was captured.
parseWireFrame :: CaptureFrame -> [Turn]
parseWireFrame frame =
  case frame.body of
    Nothing -> []
    Just raw ->
      let stripped = fromMaybe raw (T.stripPrefix ")]}'" (T.stripStart raw))
       in if T.null stripped
            then []
            else [Turn AssistantTurn frame.ts ("<!-- Raw wire frame fallback -->\n" <> T.take 4000 stripped)]


-- ============================================================================
-- HTML TagSoup -> Lightweight DOM AST
-- ============================================================================

isVoidTag :: Text -> Bool
isVoidTag t =
  t
    `elem` [ "area", "base", "br", "col", "embed", "hr", "img"
           , "input", "link", "meta", "param", "source", "track", "wbr"
           ]

-- | Strip raw-content subtrees (<script>, <style>, <noscript>, <svg>) at the token
-- level so unescaped '<' in inline JS or SVG paths never corrupts tag nesting.
stripRawTagBlocks :: [Text] -> [Tag Text] -> [Tag Text]
stripRawTagBlocks rawNames = go Nothing (0 :: Int)
  where
    go _ _ [] = []
    go Nothing _ (t@(TagOpen name _) : rest) =
      let low = T.toLower name
       in if low `elem` rawNames
            then go (Just low) 1 rest
            else t : go Nothing 0 rest
    go Nothing _ (t : rest) = t : go Nothing 0 rest
    go (Just target) depth (TagOpen name _ : rest)
      | T.toLower name == target = go (Just target) (depth + 1) rest
      | otherwise = go (Just target) depth rest
    go (Just target) depth (TagClose name : rest)
      | T.toLower name == target =
          if depth <= 1
            then go Nothing 0 rest
            else go (Just target) (depth - 1) rest
      | otherwise = go (Just target) depth rest
    go active depth (_ : rest) = go active depth rest


buildHtmlTree :: [Tag Text] -> [HtmlNode]
buildHtmlTree = go [] [] . stripRawTagBlocks ["script", "style", "noscript", "svg"]
  where
    addChild :: HtmlNode -> [HtmlNode] -> [OpenFrame] -> ([HtmlNode], [OpenFrame])
    addChild node roots [] = (node : roots, [])
    addChild node roots ((n, a, kids) : rest) = (roots, (n, a, node : kids) : rest)

    popOne :: [HtmlNode] -> [OpenFrame] -> ([HtmlNode], [OpenFrame])
    popOne roots [] = (roots, [])
    popOne roots ((n, a, revKids) : rest) =
      addChild (HtmlElem n a (reverse revKids)) roots rest

    popUntil :: Text -> [HtmlNode] -> [OpenFrame] -> ([HtmlNode], [OpenFrame])
    popUntil _ roots [] = (roots, [])
    popUntil target roots stack@((n, _, _) : _)
      | n == target = popOne roots stack
      | otherwise =
          let (roots', stack') = popOne roots stack
           in popUntil target roots' stack'

    go :: [HtmlNode] -> [OpenFrame] -> [Tag Text] -> [HtmlNode]
    go roots [] [] = reverse roots
    go roots stack [] =
      let (roots', stack') = popOne roots stack
       in go roots' stack' []
    go roots stack (TagOpen rawName rawAttrs : ts) =
      let name = T.toLower rawName
          attrs = [(T.toLower k, v) | (k, v) <- rawAttrs]
       in if isVoidTag name
            then
              let (roots', stack') = addChild (HtmlElem name attrs []) roots stack
               in go roots' stack' ts
            else go roots ((name, attrs, []) : stack) ts
    go roots stack (TagClose rawName : ts) =
      let name = T.toLower rawName
       in if isVoidTag name || not (any (\(n, _, _) -> n == name) stack)
            then go roots stack ts
            else
              let (roots', stack') = popUntil name roots stack
               in go roots' stack' ts
    go roots stack (TagText txt : ts) =
      let (roots', stack') = addChild (HtmlText txt) roots stack
       in go roots' stack' ts
    go roots stack (_ : ts) = go roots stack ts


-- ============================================================================
-- DOM Queries & Google Search AI Mode Turn Extraction
-- ============================================================================

hasClass :: Text -> [(Text, Text)] -> Bool
hasClass cls attrs =
  case lookup "class" attrs of
    Nothing -> False
    Just c -> cls `elem` T.words c

attrEq :: Text -> Text -> [(Text, Text)] -> Bool
attrEq k v attrs = lookup k attrs == Just v

findTopMost :: (HtmlNode -> Bool) -> [HtmlNode] -> [HtmlNode]
findTopMost p = concatMap step
  where
    step node
      | p node = [node]
      | HtmlElem _ _ kids <- node = findTopMost p kids
      | otherwise = []

findFirst :: (HtmlNode -> Bool) -> [HtmlNode] -> Maybe HtmlNode
findFirst p nodes = listToMaybe (findAll p nodes)

findAll :: (HtmlNode -> Bool) -> [HtmlNode] -> [HtmlNode]
findAll p = concatMap step
  where
    step node =
      let here = [node | p node]
          below = case node of
            HtmlElem _ _ kids -> findAll p kids
            HtmlText _ -> []
       in here <> below

isTurnNode :: HtmlNode -> Bool
isTurnNode (HtmlElem _ attrs _) = attrEq "data-scope-id" "turn" attrs
isTurnNode _ = False

isAssistantSubtree :: HtmlNode -> Bool
isAssistantSubtree (HtmlElem _ attrs _) =
  case lookup "data-subtree" attrs of
    Just v -> v == "aimc" || ("aim" `T.isPrefixOf` v && v /= "aimfl")
    Nothing -> False
isAssistantSubtree _ = False


extractTurnsFromTree :: Text -> [HtmlNode] -> [CapturedTurn]
extractTurnsFromTree stamp roots =
  let turnNodes = findTopMost isTurnNode roots
   in if not (null turnNodes)
        then mapMaybe (parseTurnNode stamp) turnNodes
        else
          -- Fallback if a snapshot only serialized an inner [data-subtree="aimc"] node
          mapMaybe (parseStandaloneAssistant stamp) (findTopMost isAssistantSubtree roots)


parseTurnNode :: Text -> HtmlNode -> Maybe CapturedTurn
parseTurnNode stamp (HtmlElem _ attrs kids) =
  let turnId = lookup "jsuid" attrs
      nonAssistantKids = filter (not . isAssistantSubtree) kids
      userMd = extractUserPrompt nonAssistantKids
      assistantNode = findFirst isAssistantSubtree kids
      assistantMd = assistantNode >>= extractAssistantMarkdown
   in if isJust userMd || isJust assistantMd
        then
          Just
            CapturedTurn
              { ctId = turnId
              , ctTimestamp = stamp
              , ctUser = userMd
              , ctAssistant = assistantMd
              }
        else Nothing
parseTurnNode _ _ = Nothing


parseStandaloneAssistant :: Text -> HtmlNode -> Maybe CapturedTurn
parseStandaloneAssistant stamp node =
  case extractAssistantMarkdown node of
    Just md | not (T.null md) ->
      Just
        CapturedTurn
          { ctId = Nothing
          , ctTimestamp = stamp
          , ctUser = Nothing
          , ctAssistant = Just md
          }
    _ -> Nothing


-- | Extract user prompt using primary visible DOM hooks with accessibility fallbacks.
extractUserPrompt :: [HtmlNode] -> Maybe Text
extractUserPrompt nodes =
  firstNonEmpty
    [ fmap plainTextFromNode (findFirst (isElemWith (\_ a -> attrEq "jsname" "y5v2y" a)) nodes)
    , fmap plainTextFromNode (findFirst (isElemWith (\_ a -> attrEq "jsname" "eFVkfb" a)) nodes)
    , fmap (stripYouSaid . plainTextFromNode) (findFirst (isElemWith (\t a -> t == "h2" && hasClass "iMqumd" a)) nodes)
    , extractFromCopyAria nodes
    ]
  where
    isElemWith f (HtmlElem t a _) = f t a
    isElemWith _ _ = False

    stripYouSaid txt =
      let s = T.strip txt
       in case T.stripPrefix "you said:" (T.toLower s) of
            Just _ -> T.strip (T.drop (T.length ("You said:" :: Text)) s)
            Nothing -> s

    extractFromCopyAria ns =
      case findFirst (isElemWith (\t a -> t == "button" && maybe False ("Copy " `T.isPrefixOf`) (lookup "aria-label" a))) ns of
        Just (HtmlElem _ a _) -> T.strip <$> (lookup "aria-label" a >>= T.stripPrefix "Copy ")
        _ -> Nothing

    firstNonEmpty [] = Nothing
    firstNonEmpty (Just t : rest)
      | not (T.null (T.strip t)) = Just (T.strip t)
      | otherwise = firstNonEmpty rest
    firstNonEmpty (Nothing : rest) = firstNonEmpty rest


plainTextFromNode :: HtmlNode -> Text
plainTextFromNode node =
  case pruneNoise False node of
    Nothing -> renderInlines [node]
    Just clean -> renderInlines [clean]


extractAssistantMarkdown :: HtmlNode -> Maybe Text
extractAssistantMarkdown aimcNode =
  let mainCol =
        fromMaybe
          aimcNode
          ( findFirst (isElemAttr "data-container-id" "main-col") [aimcNode]
              `orElse` findFirst (isElemAttr "jsname" "KFl8ub") [aimcNode]
          )
      bodyMd =
        case pruneNoise True mainCol of
          Nothing -> ""
          Just cleanMain -> T.strip (T.intercalate "\n\n" (renderBlock 0 cleanMain))
      sourcesMd =
        if includeCitedSources
          then renderSourcesSection (extractSidebarSources aimcNode)
          else ""
      combined =
        T.strip $
          if T.null sourcesMd || T.null bodyMd
            then bodyMd <> sourcesMd
            else bodyMd <> "\n\n" <> sourcesMd
   in if T.null combined then Nothing else Just combined
  where
    isElemAttr k v (HtmlElem _ a _) = attrEq k v a
    isElemAttr _ _ _ = False

    orElse (Just x) _ = Just x
    orElse Nothing y = y


-- | Extract unique (Title, URL) pairs from the turn's corroboration cards in rhs-col.
extractSidebarSources :: HtmlNode -> [(Text, Text)]
extractSidebarSources aimcNode =
  case findFirst isRhsCol [aimcNode] of
    Nothing -> []
    Just rhs ->
      let cards = findAll isSourceCard [rhs]
       in dedupByUrl (mapMaybe parseCard cards)
  where
    isRhsCol (HtmlElem _ a _) = attrEq "data-container-id" "rhs-col" a
    isRhsCol _ = False

    isSourceCard (HtmlElem _ a _) = attrEq "data-crb-el" "kXllB" a
    isSourceCard _ = False

    parseCard card =
      case findFirst isHttpLink [card] of
        Just (HtmlElem _ aAttrs _) -> do
          href <- lookup "href" aAttrs
          let ariaTitle = T.strip <$> lookup "aria-label" aAttrs
              domTitle = fmap renderInlines ( (\n -> [n]) <$> findFirst isTitleDiv [card] )
              title =
                case filter (not . T.null) (map (fromMaybe "") [ariaTitle, domTitle]) of
                  (t : _) -> sanitizeChars t
                  [] -> href
          pure (title, href)
        _ -> Nothing

    isHttpLink (HtmlElem "a" a _) =
      maybe False (\h -> "http://" `T.isPrefixOf` h || "https://" `T.isPrefixOf` h) (lookup "href" a)
    isHttpLink _ = False

    isTitleDiv (HtmlElem _ a _) = hasClass "gpZmoc" a
    isTitleDiv _ = False

    dedupByUrl = reverse . foldl' (\acc item@(_, u) -> if any (\(_, u0) -> u0 == u) acc then acc else item : acc) []


renderSourcesSection :: [(Text, Text)] -> Text
renderSourcesSection [] = ""
renderSourcesSection items =
  T.intercalate "\n" $
    ["#### Sources", ""] <> ["- [" <> escapeMdLinkLabel title <> "](" <> url <> ")" | (title, url) <- items]
  where
    escapeMdLinkLabel = T.replace "]" "\\]" . T.replace "[" "\\["


-- ============================================================================
-- UI Chrome & Accessibility Noise Pruning
-- ============================================================================

pruneNoise :: Bool -> HtmlNode -> Maybe HtmlNode
pruneNoise dropA11y node =
  case node of
    HtmlText _ -> Just node
    HtmlElem tag attrs kids
      | shouldPruneElem dropA11y tag attrs -> Nothing
      | otherwise -> Just (HtmlElem tag attrs (mapMaybe (pruneNoise dropA11y) kids))


shouldPruneElem :: Bool -> Text -> [(Text, Text)] -> Bool
shouldPruneElem dropA11y tag attrs =
  tag `elem` ["script", "style", "noscript", "svg", "button", "nav", "form", "input", "textarea"]
    || isJust (lookup "hidden" attrs)
    || hasHiddenStyle attrs
    || attrEq "aria-hidden" "true" attrs
    || isJust (lookup "data-ignore-copy" attrs)
    || isJust (lookup "data-skip-highlighting" attrs)
    || attrEq "data-container-id" "rhs-col" attrs
    || attrEq "data-subtree" "aimfl" attrs
    || (dropA11y && hasClass "iMqumd" attrs)
    || hasClass "Wg1cdb" attrs
    || hasCitationSuuid attrs
    || hasToolbarXid attrs
    || hasUiRole attrs
  where
    hasHiddenStyle as =
      case lookup "style" as of
        Nothing -> False
        Just st ->
          let compact = T.filter (not . isSpace) (T.toLower st)
           in "display:none" `T.isInfixOf` compact
                || "visibility:hidden" `T.isInfixOf` compact

    hasCitationSuuid as =
      case lookup "data-suuid" as of
        Nothing -> False
        Just s ->
          any (`T.isPrefixOf` s) ["nCd0md|", "X1OVdc|", "wLmfXb|", "eXTog|"]

    hasToolbarXid as =
      case lookup "data-xid" as of
        Nothing -> False
        Just x ->
          x `elem` ["Gd7Hsc", "YruvMc", "x92FHb", "a2jnbe", "aim-aside-initial-corroboration-container"]

    hasUiRole as =
      case lookup "role" as of
        Nothing -> False
        Just r ->
          r `elem` ["button", "dialog", "alert", "status", "progressbar", "menu", "menuitem", "listbox"]


-- ============================================================================
-- AST -> Clean Markdown Renderer
-- ============================================================================

-- | Legacy entry point kept for API compatibility.
htmlTagsToMarkdown :: [Tag Text] -> Text
htmlTagsToMarkdown tags =
  let nodes = mapMaybe (pruneNoise True) (buildHtmlTree tags)
   in T.strip (T.intercalate "\n\n" (concatMap (renderBlock 0) nodes))


isHeadingNode :: HtmlNode -> Bool
isHeadingNode (HtmlElem tag attrs _) =
  tag `elem` ["h1", "h2", "h3", "h4", "h5", "h6"]
    || attrEq "role" "heading" attrs
isHeadingNode _ = False


headingLevel :: Text -> [(Text, Text)] -> Int
headingLevel tag attrs =
  let rawLevel =
        case tag of
          "h1" -> Just 1
          "h2" -> Just 2
          "h3" -> Just 3
          "h4" -> Just 4
          "h5" -> Just 5
          "h6" -> Just 6
          _ -> lookup "aria-level" attrs >>= readMaybe . T.unpack
   in -- Clamp to >= 3 so turn content stays nested below "## Turn N — Assistant"
      max 3 (min 6 (fromMaybe 3 rawLevel))


isBlockNode :: HtmlNode -> Bool
isBlockNode (HtmlText _) = False
isBlockNode n@(HtmlElem tag _ kids)
  | isHeadingNode n = True
  | tag
      `elem` [ "p", "div", "section", "article", "main", "aside"
             , "header", "footer", "ul", "ol", "li", "pre"
             , "table", "blockquote", "hr", "details", "figure"
             ] =
      True
  | otherwise = any isBlockNode kids


data ChildGroup
  = InlineGroup [HtmlNode]
  | BlockSingle HtmlNode

groupChildren :: [HtmlNode] -> [ChildGroup]
groupChildren = foldr step []
  where
    step node acc
      | isBlockNode node = BlockSingle node : acc
      | otherwise =
          case acc of
            (InlineGroup ns : rest) -> InlineGroup (node : ns) : rest
            _ -> InlineGroup [node] : acc


renderBlock :: Int -> HtmlNode -> [Text]
renderBlock _ (HtmlText txt) =
  let
    s = T.strip (cleanInlineText txt)
  in
    [s | not (T.null s)]
renderBlock depth node@(HtmlElem tag attrs kids)
  | isHeadingNode node =
      let
        lvl = headingLevel tag attrs
        hashes = T.replicate lvl "#"
        title = renderInlines kids
      in
      [hashes <> " " <> title | not (T.null title)]
  | tag == "hr" = ["---"]
  | tag == "pre" = [renderCodeBlock attrs kids]
  | tag == "ul" =
      let ls = renderList depth False kids
       in [ls | not (T.null ls)]
  | tag == "ol" =
      let ls = renderList depth True kids
       in [ls | not (T.null ls)]
  | tag == "table" =
      let tbl = renderTable node
       in [tbl | not (T.null tbl)]
  | tag == "blockquote" =
      let inner = T.intercalate "\n\n" (renderMixedChildren depth kids)
          quoted = T.intercalate "\n" [if T.null l then ">" else "> " <> l | l <- T.lines inner]
       in [quoted | not (T.null (T.strip inner))]
  | otherwise =
      if any isBlockNode kids
        then renderMixedChildren depth kids
        else
          let para = renderInlines kids
           in [para | not (T.null para)]


renderMixedChildren :: Int -> [HtmlNode] -> [Text]
renderMixedChildren depth kids =
  concatMap renderGroup (groupChildren kids)
  where
    renderGroup (InlineGroup ns) =
      let txt = renderInlines ns
       in [txt | not (T.null txt)]
    renderGroup (BlockSingle b) = renderBlock depth b


renderCodeBlock :: [(Text, Text)] -> [HtmlNode] -> Text
renderCodeBlock attrs kids =
  let lang = fromMaybe "" (detectCodeLang attrs kids)
      rawCode = sanitizeChars (extractRawText kids)
      trimmedCode = T.dropWhile (== '\n') (T.dropWhileEnd isSpace rawCode)
      fence = if "```" `T.isInfixOf` trimmedCode then "````" else "```"
   in fence <> lang <> "\n" <> trimmedCode <> "\n" <> fence
  where
    extractRawText = T.concat . map nodeRaw
    nodeRaw (HtmlText t) = t
    nodeRaw (HtmlElem "br" _ _) = "\n"
    nodeRaw (HtmlElem _ _ ks) = extractRawText ks

    detectCodeLang as ks =
      langFromAttrs as `orMaybe` (
        case findFirst isCodeElem ks of
          Just (HtmlElem _ ca _) -> langFromAttrs ca
          _ -> Nothing
        )

    isCodeElem (HtmlElem "code" _ _) = True
    isCodeElem _ = False

    langFromAttrs as =
      lookup "data-lang" as
        `orMaybe` lookup "data-language" as
        `orMaybe` (lookup "class" as >>= extractLangClass . T.words)

    extractLangClass [] = Nothing
    extractLangClass (c : cs)
      | Just l <- T.stripPrefix "language-" c, not (T.null l) = Just l
      | Just l <- T.stripPrefix "lang-" c, not (T.null l) = Just l
      | otherwise = extractLangClass cs

    orMaybe (Just x) _ = Just x
    orMaybe Nothing y = y


renderList :: Int -> Bool -> [HtmlNode] -> Text
renderList depth isOrdered kids =
  let liNodes = collectListItems kids
      markers =
        if isOrdered
          then [T.pack (show i) <> ". " | i <- [1 :: Int ..]]
          else repeat "- "
      rendered = catMaybes (zipWith (renderListItem depth) markers liNodes)
   in T.intercalate "\n" rendered
  where
    catMaybes = mapMaybe id

    collectListItems [] = []
    collectListItems (n@(HtmlElem "li" _ _) : rest) = n : collectListItems rest
    collectListItems (HtmlElem t _ inner : rest)
      | t `notElem` ["ul", "ol"] = collectListItems inner <> collectListItems rest
    collectListItems (_ : rest) = collectListItems rest


renderListItem :: Int -> Text -> HtmlNode -> Maybe Text
renderListItem depth marker (HtmlElem _ _ kids) =
  let baseIndent = T.replicate (depth * 2) " "
      contIndent = T.replicate ((depth + 1) * 2) " "
      groups = groupChildren kids
      renderedGroups = mapMaybe (renderItemGroup contIndent) groups
   in case renderedGroups of
        [] -> Nothing
        (( _, firstTxt) : rest) ->
          let firstLines = T.lines firstTxt
              headedFirst =
                case firstLines of
                  [] -> baseIndent <> T.stripEnd marker
                  (l : ls) ->
                    T.intercalate "\n" ((baseIndent <> marker <> l) : map (contIndent <>) ls)
              tailTxt =
                concatMap
                  (\(isSubList, txt) -> if isSubList then ["\n" <> txt] else ["\n\n" <> txt])
                  rest
           in Just (headedFirst <> T.concat tailTxt)
  where
    renderItemGroup _ (InlineGroup ns) =
      let t = renderInlines ns
       in if T.null t then Nothing else Just (False, t)
    renderItemGroup _ (BlockSingle b@(HtmlElem tag _ _))
      | tag `elem` ["ul", "ol"] =
          let sub = T.intercalate "\n" (renderBlock (depth + 1) b)
           in if T.null sub then Nothing else Just (True, sub)
    renderItemGroup contIndent (BlockSingle b) =
      let sub = T.intercalate "\n\n" (renderBlock (depth + 1) b)
          indented = T.intercalate "\n" [if T.null l then "" else contIndent <> l | l <- T.lines sub]
       in if T.null (T.strip sub) then Nothing else Just (False, indented)
renderListItem _ _ _ = Nothing


renderTable :: HtmlNode -> Text
renderTable tableNode =
  let trNodes = findAll isTr [tableNode]
      rows = filter (not . null) (map extractCells trNodes)
      colCount = foldl' max 0 (map length rows)
   in case rows of
        [] -> ""
        _ | colCount == 0 -> ""
        (hdr : bodyRows) ->
          let padRow r = take colCount (r <> repeat "")
              fmtRow r = "| " <> T.intercalate " | " (padRow r) <> " |"
              sepRow = "| " <> T.intercalate " | " (replicate colCount "---") <> " |"
           in T.intercalate "\n" (fmtRow hdr : sepRow : map fmtRow bodyRows)
  where
    isTr (HtmlElem "tr" _ _) = True
    isTr _ = False

    extractCells (HtmlElem _ _ kids) =
      [ escapeCell (renderInlines cellKids)
      | HtmlElem cellTag _ cellKids <- kids
      , cellTag `elem` ["th", "td"]
      ]
    extractCells _ = []

    escapeCell =
      T.replace "|" "\\|"
        . T.intercalate "<br>"
        . filter (not . T.null)
        . map T.strip
        . T.lines


-- ============================================================================
-- Inline Formatting (Preserving Boundary Whitespace)
-- ============================================================================

renderInlines :: [HtmlNode] -> Text
renderInlines = T.strip . renderInlineNodes

renderInlineNodes :: [HtmlNode] -> Text
renderInlineNodes = joinInlineChunks . map renderOneInline
  where
    renderOneInline (HtmlText txt) = cleanInlineText txt
    renderOneInline (HtmlElem tag attrs kids)
      | tag == "br" = "\n"
      | tag `elem` ["strong", "b", "mark"] = wrapInlineMarker "**" (renderInlineNodes kids)
      | tag `elem` ["em", "i"] = wrapInlineMarker "*" (renderInlineNodes kids)
      | tag `elem` ["del", "s"] = wrapInlineMarker "~~" (renderInlineNodes kids)
      | tag == "code" = renderInlineCode (extractInlineCodeText kids)
      | tag == "a" = renderInlineLink attrs kids
      | otherwise = renderInlineNodes kids

    extractInlineCodeText = T.concat . map codeTxt
    codeTxt (HtmlText t) = t
    codeTxt (HtmlElem _ _ ks) = extractInlineCodeText ks


renderInlineLink :: [(Text, Text)] -> [HtmlNode] -> Text
renderInlineLink attrs kids =
  let rawInner = renderInlineNodes kids
      label = T.strip rawInner
      lead = if not (T.null rawInner) && isSpace (T.head rawInner) then " " else ""
      trail = if not (T.null rawInner) && isSpace (T.last rawInner) then " " else ""
      href = T.strip (fromMaybe "" (lookup "href" attrs))
      badHref = T.null href || "javascript:" `T.isPrefixOf` T.toLower href
   in if T.null label
        then ""
        else
          if badHref
            then lead <> label <> trail
            else lead <> "[" <> label <> "](" <> href <> ")" <> trail


wrapInlineMarker :: Text -> Text -> Text
wrapInlineMarker marker raw =
  let core = T.strip raw
      lead = if not (T.null raw) && isSpace (T.head raw) then " " else ""
      trail = if not (T.null raw) && isSpace (T.last raw) then " " else ""
   in if T.null core
        then ""
        else lead <> marker <> core <> marker <> trail


renderInlineCode :: Text -> Text
renderInlineCode raw =
  let cleaned = sanitizeChars raw
      core = T.strip cleaned
      lead = if not (T.null cleaned) && isSpace (T.head cleaned) then " " else ""
      trail = if not (T.null cleaned) && isSpace (T.last cleaned) then " " else ""
   in if T.null core
        then ""
        else
          let fence = if "`" `T.isInfixOf` core then "``" else "`"
              padded =
                if "`" `T.isPrefixOf` core || "`" `T.isSuffixOf` core
                  then " " <> core <> " "
                  else core
           in lead <> fence <> padded <> fence <> trail


sanitizeChars :: Text -> Text
sanitizeChars =
  T.replace "\x00a0" " "
    . T.filter (\c -> c /= '\x2060' && c /= '\x200b' && c /= '\r')


cleanInlineText :: Text -> Text
cleanInlineText raw =
  let s = sanitizeChars raw
   in if T.null s
        then ""
        else
          let parts = T.words s
              hasLead = isSpace (T.head s)
              hasTrail = isSpace (T.last s)
           in case parts of
                [] -> " "
                _ ->
                  (if hasLead then " " else "")
                    <> T.unwords parts
                    <> (if hasTrail then " " else "")


joinInlineChunks :: [Text] -> Text
joinInlineChunks = foldl' step ""
  where
    step acc chunk
      | T.null chunk = acc
      | T.null acc = chunk
      | T.last acc == '\n' = acc <> T.dropWhile (== ' ') chunk
      | T.head chunk == '\n' = T.dropWhileEnd (== ' ') acc <> chunk
      | T.last acc == ' ' && T.head chunk == ' ' = acc <> T.drop 1 chunk
      | otherwise = acc <> chunk


-- ============================================================================
-- Multi-Snapshot Reconciliation & Deduplication
-- ============================================================================

-- | Reconcile turns across multiple chronological DOM snapshots so streaming
-- partial answers upgrade in-place while repeated prompts in the same thread remain distinct.
mergeSnapshotTurns :: [[CapturedTurn]] -> [CapturedTurn]
mergeSnapshotTurns = foldl' mergeOneSnapshot []
  where
    mergeOneSnapshot :: [CapturedTurn] -> [CapturedTurn] -> [CapturedTurn]
    mergeOneSnapshot existing snap = fst (foldl' step (existing, []) snap)

    step :: ([CapturedTurn], [Int]) -> CapturedTurn -> ([CapturedTurn], [Int])
    step (acc, matchedIdxs) cand =
      case findMatchIndex acc matchedIdxs cand of
        Nothing -> (acc <> [cand], matchedIdxs <> [length acc])
        Just idx ->
          let updated =
                zipWith
                  (\i old -> if i == idx then mergeTurnPair old cand else old)
                  [0 ..]
                  acc
           in (updated, matchedIdxs <> [idx])

    findMatchIndex :: [CapturedTurn] -> [Int] -> CapturedTurn -> Maybe Int
    findMatchIndex acc matchedIdxs cand =
      let unmatched = filter (\(i, _) -> i `notElem` matchedIdxs) (zip [0 ..] acc)
          byId =
            case ctId cand of
              Just cid | not (T.null cid) ->
                fst <$> find (\(_, t) -> ctId t == Just cid) unmatched
              _ -> Nothing
          byPrompt =
            case ctUser cand of
              Just u | not (T.null u) ->
                fst <$> find (\(_, t) -> ctUser t == Just u) unmatched
              _ -> Nothing
          byStandaloneReply =
            case (ctId cand, ctUser cand, ctAssistant cand) of
              (Nothing, Nothing, Just a) ->
                fst <$> find (\(_, t) -> isNothing (ctUser t) && ctAssistant t == Just a) unmatched
              _ -> Nothing
       in byId `firstJust` byPrompt `firstJust` byStandaloneReply

    isNothing Nothing = True
    isNothing _ = False

    firstJust (Just x) _ = Just x
    firstJust Nothing y = y


mergeTurnPair :: CapturedTurn -> CapturedTurn -> CapturedTurn
mergeTurnPair old new =
  let pickLonger (Just a) (Just b) = if T.length b >= T.length a then Just b else Just a
      pickLonger (Just a) Nothing = Just a
      pickLonger Nothing (Just b) = Just b
      pickLonger Nothing Nothing = Nothing
      bestAssistant = pickLonger (ctAssistant old) (ctAssistant new)
      stamp =
        if bestAssistant /= ctAssistant old
          then ctTimestamp new
          else ctTimestamp old
   in CapturedTurn
        { ctId = if isJust (ctId new) then ctId new else ctId old
        , ctTimestamp = stamp
        , ctUser = pickLonger (ctUser old) (ctUser new)
        , ctAssistant = bestAssistant
        }


-- | Retained for callers deduplicating flat [Turn] lists directly.
deduplicateTurns :: [Turn] -> [Turn]
deduplicateTurns = reverse . foldl' step []
  where
    step seen t
      | any (\s -> turnRole s == turnRole t && turnMarkdown s == turnMarkdown t) seen = seen
      | otherwise = t : seen


-- ============================================================================
-- Docimp Markdown Output Renderer
-- ============================================================================

renderDocimpMarkdown :: [CaptureFrame] -> [Turn] -> Text
renderDocimpMarkdown frames turns =
  let sid = case frames of
        (f : _) -> sessionId f
        [] -> "unknown-session"
      firstTs = case frames of
        (f : _) -> ts f
        [] -> ""
      header =
        T.unlines
          [ "---"
          , "source: google-ai-mode"
          , "session_id: " <> sid
          , "captured_at: " <> firstTs
          , "turn_count: " <> T.pack (show (length turns))
          , "---"
          , ""
          , "# AI Mode Conversation (" <> sid <> ")"
          , ""
          ]
      bodyBlocks = zipWith renderTurn [1 :: Int ..] turns
   in header <> T.intercalate "\n\n---\n\n" bodyBlocks <> "\n"


renderTurn :: Int -> Turn -> Text
renderTurn idx turn =
  let heading = case turn.turnRole of
        UserTurn -> "## Turn " <> T.pack (show idx) <> " — User"
        AssistantTurn -> "## Turn " <> T.pack (show idx) <> " — Assistant"
   in T.unlines [heading, "", turn.turnMarkdown]