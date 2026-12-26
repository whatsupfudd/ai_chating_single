{-# LANGUAGE DeriveGeneric #-}

module Logic.Ingest where

import Data.Aeson (FromJSON, eitherDecodeStrict)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.List (nub)
import Data.Maybe (catMaybes, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.IO as TIO
import GHC.Generics (Generic)
import System.Environment (getArgs)
import Text.HTML.TagSoup (Tag (..), parseTags)


data CaptureFrame = CaptureFrame {
    sessionId :: Text
  , ts :: Text
  , kind :: Text   -- "wire" | "dom_snapshot"
  , url :: Maybe Text
  , body :: Maybe Text
  }
  deriving (Show, Generic)

instance FromJSON CaptureFrame


data TurnRole =
    UserTurn
  | AssistantTurn
  deriving (Eq, Show)

data Turn = Turn {
    turnRole :: TurnRole
  , turnTimestamp :: Text
  , turnMarkdown :: Text
  }
  deriving (Eq, Show)


process :: FilePath -> FilePath -> IO ()
process source target = do
  raw <- BS.readFile source
  let
    rawLines = filter (not . BS.null) (BS.split 10 raw)
    frames = mapMaybe (either (const Nothing) Just . eitherDecodeStrict) rawLines
    turns = extractConversation frames
    mdDoc = renderDocimpMarkdown frames turns
  putStrLn $ "@[process] frames: " <> show (length frames)
  -- putStrLn $ "@[process] frames: " <> show frames
  TIO.writeFile target mdDoc
  putStrLn $ "@[process] # turns: " <> show (length turns)


-- | Extract turns from hydrated DOM snapshots (preferred) or fall back to wire HTML fragments.
extractConversation :: [CaptureFrame] -> [Turn]
extractConversation frames =
  let
    snapshots = [f | f <- frames, kind f == "dom_snapshot"]
    wireFrames = [f | f <- frames, kind f == "wire"]
    domTurns = concatMap parseSnapshotHtml snapshots
  in
  if not (null wireFrames) then
    concatMap parseWireFrame wireFrames
  else
    deduplicateTurns domTurns


-- | Walk TagSoup stream of #rcnt / main to extract User prompts and AI Mode responses.
parseSnapshotHtml :: CaptureFrame -> [Turn]
parseSnapshotHtml frame =
  case frame.body of
    Nothing -> []
    Just html ->
      let
        tags = parseTags html
      in
      extractBlocks frame.ts tags


-- | Fallback parser for raw /async/folif frames when DOM snapshot was not taken.
parseWireFrame :: CaptureFrame -> [Turn]
parseWireFrame frame =
  case frame.body of
    Nothing -> []
    Just raw ->
      let
        stripped = maybe raw id (T.stripPrefix ")]}'" (T.stripStart raw))
      in
      if T.null stripped then
        []
      else
        [Turn AssistantTurn frame.ts ("<!-- Raw wire frame fallback -->\n" <> T.take 4000 stripped)]


-- | Heuristic state machine over hydrated Google Search AI Mode DOM nodes.
-- Adjust attribute matchers (e.g., data-q, data-attrid, role="heading") as Google updates classes.
extractBlocks :: Text -> [Tag Text] -> [Turn]
extractBlocks stamp = go []
  where
    go acc [] = reverse acc
    go acc (TagOpen tag attrs : rest)
      | Just q <- lookup "data-q" attrs, not (T.null (T.strip q)) =
          go (Turn UserTurn stamp (T.strip q) : acc) rest
      | tag `elem` ["div", "section"]
      , Just attrId <- lookup "data-attrid" attrs
      , "aimode" `T.isInfixOf` T.toLower attrId =
          let (inner, after) = collectUntilClose tag rest
              md = htmlTagsToMarkdown inner
           in if T.null (T.strip md)
                then go acc after
                else go (Turn AssistantTurn stamp md : acc) after
    go acc (_ : rest) = go acc rest

collectUntilClose :: Text -> [Tag Text] -> ([Tag Text], [Tag Text])
collectUntilClose target = go (1 :: Int) []
  where
    go _ acc [] = (reverse acc, [])
    go 0 acc remTags = (reverse acc, remTags)
    go depth acc (t@(TagOpen n _) : ts)
      | n == target = go (depth + 1) (t : acc) ts
      | otherwise = go depth (t : acc) ts
    go depth acc (t@(TagClose n) : ts)
      | n == target =
          if depth == 1
            then (reverse acc, ts)
            else go (depth - 1) (t : acc) ts
      | otherwise = go depth (t : acc) ts
    go depth acc (t : ts) = go depth (t : acc) ts


-- | Convert hydrated HTML subtrees to clean Markdown preserving code fences, lists, and links.
htmlTagsToMarkdown :: [Tag Text] -> Text
htmlTagsToMarkdown = T.strip . collapseBlankLines . go False []
  where
    go _ acc [] = T.concat (reverse acc)
    go inPre acc (TagOpen "pre" _ : ts) = go True ("\n```\n" : acc) ts
    go _ acc (TagClose "pre" : ts) = go False ("\n```\n" : acc) ts
    go inPre acc (TagOpen "code" _ : ts)
      | not inPre = go inPre ("`" : acc) ts
      | otherwise = go inPre acc ts
    go inPre acc (TagClose "code" : ts)
      | not inPre = go inPre ("`" : acc) ts
      | otherwise = go inPre acc ts
    go inPre acc (TagOpen "li" _ : ts) = go inPre ("\n- " : acc) ts
    go inPre acc (TagOpen "p" _ : ts) = go inPre ("\n\n" : acc) ts
    go inPre acc (TagOpen "br" _ : ts) = go inPre ("\n" : acc) ts
    go inPre acc (TagOpen "h2" _ : ts) = go inPre ("\n\n### " : acc) ts
    go inPre acc (TagOpen "h3" _ : ts) = go inPre ("\n\n#### " : acc) ts
    go inPre acc (TagOpen "a" attrs : ts) =
      let href = maybe "" id (lookup "href" attrs)
          (linkTags, rest) = collectUntilClose "a" ts
          label = T.strip (htmlTagsToMarkdown linkTags)
          mdLink =
            if T.null href || T.null label
              then label
              else "[" <> label <> "](" <> href <> ")"
       in go inPre (mdLink : acc) rest
    go inPre acc (TagText txt : ts) =
      let clean = if inPre then txt else normalizeSpaces txt
       in go inPre (clean : acc) ts
    go inPre acc (_ : ts) = go inPre acc ts


normalizeSpaces :: Text -> Text
normalizeSpaces = T.unwords . T.words

collapseBlankLines :: Text -> Text
collapseBlankLines = T.intercalate "\n\n" . filter (not . T.null) . map T.strip . T.splitOn "\n\n"


-- | Preserve order while dropping repeated turns captured across intermittent snapshots.
deduplicateTurns :: [Turn] -> [Turn]
deduplicateTurns = dedupTurn []
  where
  dedupTurn seen [] = reverse seen
  dedupTurn seen (t : ts)
    | any (\s -> turnRole s == turnRole t && turnMarkdown s == turnMarkdown t) seen = dedupTurn seen ts
    | otherwise = dedupTurn (t : seen) ts


-- | Format Markdown for FUDD's docimp ingestion pipeline (YAML frontmatter + H1/H2 turn hierarchy).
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
  let
    heading = case turn.turnRole of
      UserTurn -> "## Turn " <> T.pack (show idx) <> " — User"
      AssistantTurn -> "## Turn " <> T.pack (show idx) <> " — Assistant"
  in
  T.unlines [heading, "", turn.turnMarkdown]
