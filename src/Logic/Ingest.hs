{-# LANGUAGE DeriveGeneric #-}
module Logic.Ingest where

import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BSB
import qualified Data.ByteString.Lazy as BL
import Data.Char (chr, digitToInt, isHexDigit, isSpace, ord)
import Data.List (find, foldl')
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TEE
import qualified Data.Text.IO as TIO
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Builder as TB
import Data.Word (Word8)

import GHC.Generics (Generic)
import Data.Aeson (FromJSON (..), eitherDecodeStrict, withObject, (.:?))

import Text.HTML.TagSoup (Tag (..), parseTags)
import Text.Read (readMaybe)


-- | Toggle whether unique source cards from the turn's right-hand corroboration
-- sidebar (data-container-id="rhs-col" / data-crb-el="kXllB") are appended under "#### Sources".
includeCitedSources :: Bool
includeCitedSources = True


data CaptureFrame = CaptureFrame
  { sessionId :: Text
  , ts :: Text
  , kind :: Text -- "wire" | "dom_snapshot"
  , url :: Maybe Text
  , body :: Maybe Text
  , status :: Maybe Int
  , mimeType :: Maybe Text
  , base64Encoded :: Maybe Bool
  , frameError :: Maybe Text
  }
  deriving (Show, Generic)

instance FromJSON CaptureFrame where
  parseJSON = withObject "CaptureFrame" $ \v -> do
    mSid <- v .:? "sessionId"
    mTs <- v .:? "ts"
    mKind <- v .:? "kind"
    mUrl <- v .:? "url"
    mBody <- v .:? "body"
    mStatus <- v .:? "status"
    mMime <- v .:? "mimeType"
    mB64 <- v .:? "base64Encoded"
    mErr <- v .:? "error"
    let cleanSid =
          case mSid of
            Just s | not (T.null (T.strip s)) -> T.strip s
            _ -> "unassigned-session"
    pure
      CaptureFrame
        { sessionId = cleanSid
        , ts = fromMaybe "" mTs
        , kind = fromMaybe "wire" mKind
        , url = mUrl
        , body = mBody
        , status = mStatus
        , mimeType = mMime
        , base64Encoded = mB64
        , frameError = mErr
        }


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

data ConversationSession = ConversationSession
  { csSessionId :: Text
  , csCapturedAt :: Text
  , csTurns :: [Turn]
  }
  deriving (Eq, Show)

-- | Intermediate representation of one Q&A exchange.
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
      grouped = groupFramesBySession frames
      aiSessions = extractSessions frames
      totalTurns = sum (map (length . csTurns) aiSessions)
      mdDoc = renderSessionsMarkdown frames aiSessions
  putStrLn $
    "@[process] lines: "
      <> show (length rawLines)
      <> ", decoded frames: "
      <> show (length frames)
      <> ", total sessions: "
      <> show (length grouped)
      <> ", AI Mode sessions: "
      <> show (length aiSessions)
  TIO.writeFile target mdDoc
  putStrLn $ "@[process] # turns: " <> show totalTurns


-- ============================================================================
-- Session Grouping, Filtering & Turn Extraction
-- ============================================================================

-- | Group interleaved multi-tab frames by sessionId while preserving first-seen
-- session order and per-session chronological frame order.
groupFramesBySession :: [CaptureFrame] -> [(Text, [CaptureFrame])]
groupFramesBySession frames =
  let order = reverse (foldl' (\seen f -> if f.sessionId `elem` seen then seen else f.sessionId : seen) [] frames)
   in [(sid, [f | f <- frames, f.sessionId == sid]) | sid <- order]


-- | Extract only sessions that contain actual Google Search AI Mode conversation turns.
extractSessions :: [CaptureFrame] -> [ConversationSession]
extractSessions frames =
  mapMaybe buildSession (groupFramesBySession frames)
  where
    buildSession (sid, sFrames) =
      let turns = extractSessionTurns sFrames
          firstTs =
            case sFrames of
              (f : _) -> f.ts
              [] -> ""
       in if null turns
            then Nothing
            else
              Just
                ConversationSession
                  { csSessionId = sid
                  , csCapturedAt = firstTs
                  , csTurns = turns
                  }


-- | Flat turn extractor across all valid AI Mode sessions (kept for API compatibility).
extractConversation :: [CaptureFrame] -> [Turn]
extractConversation = concatMap csTurns . extractSessions


-- | Reconstruct a single session's conversation by combining turns recovered from
-- AI Mode wire frames (/async/folif, /async/folwr, udm=50) and hydrated DOM snapshots.
extractSessionTurns :: [CaptureFrame] -> [Turn]
extractSessionTurns sFrames =
  let wireFrames = [f | f <- sFrames, f.kind == "wire"]
      domFrames = [f | f <- sFrames, f.kind == "dom_snapshot"]
      wireCaptures = extractWireCaptures wireFrames
      domCaptures = map parseSnapshotCapturedTurns domFrames
      merged =
        filter hasAssistantReply $
          mergeSnapshotTurns (wireCaptures <> domCaptures)
   in concatMap capturedTurnToTurns merged
  where
  hasAssistantReply :: CapturedTurn -> Bool
  hasAssistantReply ct = case ct.ctAssistant of
        Just a -> not (T.null (T.strip a))
        Nothing -> False


-- | Walk a session's wire frames in order, tracking any bootstrap /search?udm=50&q=...
-- query so subsequent /async/folif answer fragments inherit the prompt if needed.
extractWireCaptures :: [CaptureFrame] -> [[CapturedTurn]]
extractWireCaptures = reverse . snd . foldl' step (Nothing, [])
  where
    step :: (Maybe Text, [[CapturedTurn]]) -> CaptureFrame -> (Maybe Text, [[CapturedTurn]])
    step (pendingQ, acc) frame
      | not (isHealthyFrame frame) = (pendingQ, acc)
      | isIgnoredNoiseUrl frameUrl = (pendingQ, acc)
      | otherwise =
          let urlQ = frame.url >>= extractUrlQueryParam "q"
              nextPendingQ =
                if isAiModeUrl frameUrl && isJust urlQ
                  then urlQ
                  else pendingQ
           in case decodeFrameHtml frame of
                Nothing -> (nextPendingQ, acc)
                Just html
                  | not (isAiModeUrl frameUrl || hasAiModeHtmlSignature html) ->
                      (nextPendingQ, acc)
                  | otherwise ->
                      let fallbackQ = firstNonEmptyText [urlQ, nextPendingQ]
                          turns = parseHtmlToCapturedTurns True frame.ts fallbackQ html
                       in if null turns
                            then (nextPendingQ, acc)
                            else (Nothing, turns : acc)
      where
        frameUrl = fromMaybe "" frame.url


parseSnapshotHtml :: CaptureFrame -> [Turn]
parseSnapshotHtml = concatMap capturedTurnToTurns . parseSnapshotCapturedTurns


parseSnapshotCapturedTurns :: CaptureFrame -> [CapturedTurn]
parseSnapshotCapturedTurns frame
  | not (isHealthyFrame frame) = []
  | otherwise =
      case decodeFrameHtml frame of
        Nothing -> []
        Just html
          | not (hasAiModeHtmlSignature html) -> []
          | otherwise ->
              let urlQ = frame.url >>= extractUrlQueryParam "q"
               in parseHtmlToCapturedTurns False frame.ts urlQ html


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


isHealthyFrame :: CaptureFrame -> Bool
isHealthyFrame frame =
  isNothing frame.frameError
    && maybe True (\s -> s >= 200 && s < 300) frame.status


isAiModeUrl :: Text -> Bool
isAiModeUrl u =
  let low = T.toLower u
   in "/async/folif" `T.isInfixOf` low
        || "/async/folwr" `T.isInfixOf` low
        || "udm=50" `T.isInfixOf` low


isIgnoredNoiseUrl :: Text -> Bool
isIgnoredNoiseUrl u =
  let low = T.toLower u
   in any
        (`T.isInfixOf` low)
        [ "/async/bgasy"
        , "/async/hpba"
        , "/async/ecr"
        , "/async/ud732d"
        , "/gen_204"
        , "/client_204"
        , "/complete/search"
        , "/log?"
        ]


hasAiModeHtmlSignature :: Text -> Bool
hasAiModeHtmlSignature html =
  any
    (`T.isInfixOf` html)
    [ "data-scope-id=\"turn\""
    , "data-scope-id='turn'"
    , "data-subtree=\"aimc\""
    , "data-subtree='aimc'"
    , "data-dvz-sf=\"aim\""
    , "Zkbeff"
    , "data-mstk="
    , "AI Mode reply for "
    ]


-- ============================================================================
-- Wire Payload Decoding (Base64 + XSSI + JS/JSON String Unescaping + URL Query)
-- ============================================================================

decodeFrameHtml :: CaptureFrame -> Maybe Text
decodeFrameHtml frame = do
  rawBody <- frame.body
  let decodedText =
        if frame.base64Encoded == Just True
          then TE.decodeUtf8With TEE.lenientDecode (decodeBase64Lenient rawBody)
          else rawBody
      xssiStripped = stripXssiPrefix decodedText
      prepared = prepareWireHtml xssiStripped
  if T.null (T.strip prepared)
    then Nothing
    else Just prepared


stripXssiPrefix :: Text -> Text
stripXssiPrefix txt =
  let trimmed = T.stripStart txt
   in case T.stripPrefix ")]}'" trimmed of
        Just rest -> T.dropWhile (\c -> c == '\n' || c == '\r') rest
        Nothing -> txt


-- | Unescape JSON/JS-encoded HTML fragments (\u003c, \x3c, \") only when literal
-- unescaped AI Mode HTML markers are absent and escaped tags are present.
prepareWireHtml :: Text -> Text
prepareWireHtml raw
  | hasLiteralAiHtml raw = raw
  | hasEscapedHtml raw = unescapeJsHtml raw
  | otherwise = raw
  where
    hasLiteralAiHtml t =
      ("<div" `T.isInfixOf` t || "<span" `T.isInfixOf` t)
        && any
          (`T.isInfixOf` t)
          [ "data-scope-id=\"turn\""
          , "data-subtree=\"aimc\""
          , "class=\"Zkbeff\""
          , "Zkbeff"
          , "n6owBd"
          , "T286Pc"
          , "data-container-id=\"main-col\""
          ]

    hasEscapedHtml t =
      ("\\u003c" `T.isInfixOf` t || "\\u003C" `T.isInfixOf` t || "\\x3c" `T.isInfixOf` t || "\\x3C" `T.isInfixOf` t)
        && any (`T.isInfixOf` t) ["aimc", "Zkbeff", "n6owBd", "T286Pc", "turn", "main-col"]


unescapeJsHtml :: Text -> Text
unescapeJsHtml = TL.toStrict . TB.toLazyText . go
  where
    go txt =
      let (prefix, rest) = T.breakOn "\\" txt
       in TB.fromText prefix
            <> case T.uncons rest of
              Nothing -> mempty
              Just (_, afterSlash) -> handleEscape afterSlash

    handleEscape s =
      case T.uncons s of
        Nothing -> TB.singleton '\\'
        Just (c, rest) ->
          case c of
            'n' -> TB.singleton '\n' <> go rest
            'r' -> TB.singleton '\r' <> go rest
            't' -> TB.singleton '\t' <> go rest
            '"' -> TB.singleton '"' <> go rest
            '\'' -> TB.singleton '\'' <> go rest
            '/' -> TB.singleton '/' <> go rest
            '\\' -> TB.singleton '\\' <> go rest
            'x'
              | Just (h2, afterHex) <- takeExactHex 2 rest ->
                  TB.singleton (chr h2) <> go afterHex
            'u'
              | Just (hi, afterHi) <- takeExactHex 4 rest ->
                  if hi >= 0xD800 && hi <= 0xDBFF
                    then case T.stripPrefix "\\u" afterHi of
                      Just afterLowPrefix
                        | Just (lo, afterLo) <- takeExactHex 4 afterLowPrefix
                        , lo >= 0xDC00 && lo <= 0xDFFF ->
                            let cp = 0x10000 + ((hi - 0xD800) `shiftL` 10) + (lo - 0xDC00)
                             in TB.singleton (chr cp) <> go afterLo
                      _ -> TB.singleton '\xFFFD' <> go afterHi
                    else
                      if hi >= 0xDC00 && hi <= 0xDFFF
                        then TB.singleton '\xFFFD' <> go afterHi
                        else TB.singleton (chr hi) <> go afterHi
            _ -> TB.singleton '\\' <> TB.singleton c <> go rest

    takeExactHex n t =
      let h = T.take n t
       in if T.length h == n && T.all isHexDigit h
            then Just (T.foldl' (\acc ch -> acc * 16 + digitToInt ch) 0 h, T.drop n t)
            else Nothing


-- | Pure RFC 4648 Base64 decoder (standard & URL-safe alphabets).
decodeBase64Lenient :: Text -> BS.ByteString
decodeBase64Lenient = BL.toStrict . BSB.toLazyByteString . go [] . T.unpack
  where
    b64Val :: Char -> Maybe Int
    b64Val c
      | c >= 'A' && c <= 'Z' = Just (ord c - ord 'A')
      | c >= 'a' && c <= 'z' = Just (ord c - ord 'a' + 26)
      | c >= '0' && c <= '9' = Just (ord c - ord '0' + 52)
      | c == '+' || c == '-' = Just 62
      | c == '/' || c == '_' = Just 63
      | otherwise = Nothing

    w8 :: Int -> BSB.Builder
    w8 = BSB.word8 . (fromIntegral :: Int -> Word8)

    emitQuad :: Int -> Int -> Int -> Int -> BSB.Builder
    emitQuad a b c d =
      w8 ((a `shiftL` 2) .|. (b `shiftR` 4))
        <> w8 (((b .&. 0x0F) `shiftL` 4) .|. (c `shiftR` 2))
        <> w8 (((c .&. 0x03) `shiftL` 6) .|. d)

    flushRem :: [Int] -> BSB.Builder
    flushRem [c, b, a] =
      w8 ((a `shiftL` 2) .|. (b `shiftR` 4))
        <> w8 (((b .&. 0x0F) `shiftL` 4) .|. (c `shiftR` 2))
    flushRem [b, a] =
      w8 ((a `shiftL` 2) .|. (b `shiftR` 4))
    flushRem _ = mempty

    go :: [Int] -> String -> BSB.Builder
    go buf [] = flushRem buf
    go buf ('=' : _) = flushRem buf
    go buf (ch : rest) =
      case b64Val ch of
        Nothing -> go buf rest
        Just v ->
          case buf of
            [c, b, a] -> emitQuad a b c v <> go [] rest
            _ -> go (v : buf) rest


-- | Extract and percent-decode a query parameter (such as "q") from a request URL.
extractUrlQueryParam :: Text -> Text -> Maybe Text
extractUrlQueryParam paramName rawUrl =
  let noFrag = fst (T.breakOn "#" rawUrl)
      (_, afterQ) = T.breakOn "?" noFrag
      queryStr = T.drop 1 afterQ
      pairs = T.splitOn "&" queryStr
      matchPair p =
        let (k, eqVal) = T.breakOn "=" p
         in if k == paramName && not (T.null eqVal)
              then Just (percentDecode (T.drop 1 eqVal))
              else Nothing
   in case mapMaybe matchPair pairs of
        (val : _) | not (T.null (T.strip val)) -> Just (T.strip val)
        _ -> Nothing


percentDecode :: Text -> Text
percentDecode =
  TE.decodeUtf8With TEE.lenientDecode . BL.toStrict . BSB.toLazyByteString . go . T.unpack
  where
    go [] = mempty
    go ('+' : cs) = BSB.word8 32 <> go cs
    go ('%' : h1 : h2 : cs)
      | isHexDigit h1 && isHexDigit h2 =
          let byte = (fromIntegral (digitToInt h1 * 16 + digitToInt h2) :: Word8)
           in BSB.word8 byte <> go cs
    go (c : cs) = BSB.lazyByteString (BL.fromStrict (TE.encodeUtf8 (T.singleton c))) <> go cs


-- ============================================================================
-- HTML TagSoup -> Lightweight DOM AST
-- ============================================================================

isVoidTag :: Text -> Bool
isVoidTag t =
  t
    `elem` [ "area", "base", "br", "col", "embed", "hr", "img"
           , "input", "link", "meta", "param", "source", "track", "wbr"
           ]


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
-- DOM Queries & Turn Extraction (Hydrated Snapshots + Streamed /async/folif)
-- ============================================================================

hasClass :: Text -> [(Text, Text)] -> Bool
hasClass cls attrs =
  case lookup "class" attrs of
    Nothing -> False
    Just c -> cls `elem` T.words c

attrEq :: Text -> Text -> [(Text, Text)] -> Bool
attrEq k v attrs = lookup k attrs == Just v

firstNonEmptyText :: [Maybe Text] -> Maybe Text
firstNonEmptyText [] = Nothing
firstNonEmptyText (Just t : rest)
  | not (T.null (T.strip t)) = Just (T.strip t)
  | otherwise = firstNonEmptyText rest
firstNonEmptyText (Nothing : rest) = firstNonEmptyText rest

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
  hasClass "Zkbeff" attrs
    || case lookup "data-subtree" attrs of
      Just v -> v == "aimc" || ("aim" `T.isPrefixOf` v && v /= "aimfl")
      Nothing -> False
isAssistantSubtree _ = False


-- | Parse an HTML document or /async/folif stream into CapturedTurns.
-- Handles:
--   1. Multi-turn [data-scope-id="turn"] DOM trees (snapshots & thread-restore wire responses)
--   2. [data-subtree="aimc"] / .Zkbeff single-turn wire responses
--   3. Progressive /async/folif streams where an initial shell's main-col is empty and
--      content chunks follow later in the same HTTP response body.
parseHtmlToCapturedTurns :: Bool -> Text -> Maybe Text -> Text -> [CapturedTurn]
parseHtmlToCapturedTurns isWire stamp fallbackPrompt html =
  let roots =
        if isWire
          then [n | n@(HtmlElem _ _ _) <- buildHtmlTree (parseTags html)]
          else buildHtmlTree (parseTags html)
      turnNodes = findTopMost isTurnNode roots
   in case turnNodes of
        (_ : _) ->
          let parsed = mapMaybe (parseTurnNode stamp) turnNodes
           in case parsed of
                -- Live streamed /async/folif: 1 turn shell at top, streamed chunks outside it
                [single]
                  | isNothing single.ctAssistant ->
                      let nonTurnRoots = filter (not . isTurnNode) roots
                          streamedAns = extractStreamedWireMarkdown roots nonTurnRoots
                       in [ single
                              { ctUser = firstNonEmptyText [single.ctUser, extractReplyForPrompt roots, fallbackPrompt]
                              , ctAssistant = streamedAns
                              }
                          | isJust single.ctUser || isJust streamedAns
                          ]
                [single]
                  | isNothing single.ctUser ->
                      [single {ctUser = firstNonEmptyText [extractReplyForPrompt roots, fallbackPrompt]}]
                _ -> parsed
        [] ->
          let subtrees = findTopMost isAssistantSubtree roots
           in case subtrees of
                (_ : _) ->
                  let parsedSubs = map (parseStandaloneSubtree stamp) subtrees
                   in case parsedSubs of
                        [(mId, mPrompt, Nothing)] ->
                          let streamedAns = extractStreamedWireMarkdown roots roots
                              bestPrompt = firstNonEmptyText [mPrompt, extractReplyForPrompt roots, fallbackPrompt]
                           in [ CapturedTurn mId stamp bestPrompt streamedAns
                              | isJust streamedAns
                              ]
                        [(mId, mPrompt, Just ans)] ->
                          [CapturedTurn mId stamp (firstNonEmptyText [mPrompt, fallbackPrompt]) (Just ans)]
                        many ->
                          [ CapturedTurn mId stamp mPrompt (Just ans)
                          | (mId, mPrompt, Just ans) <- many
                          ]
                []
                  | isWire ->
                      case extractStreamedWireMarkdown roots roots of
                        Just ans ->
                          let prompt = firstNonEmptyText [extractReplyForPrompt roots, fallbackPrompt]
                           in [CapturedTurn Nothing stamp prompt (Just ans)]
                        Nothing -> []
                  | otherwise -> []


parseTurnNode :: Text -> HtmlNode -> Maybe CapturedTurn
parseTurnNode stamp turnElem@(HtmlElem _ attrs kids) =
  let turnId = lookup "jsuid" attrs
      nonAssistantKids = filter (not . isAssistantSubtree) kids
      userMd =
        firstNonEmptyText
          [ extractUserPrompt nonAssistantKids
          , extractReplyForPrompt [turnElem]
          ]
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


parseStandaloneSubtree :: Text -> HtmlNode -> (Maybe Text, Maybe Text, Maybe Text)
parseStandaloneSubtree _ node@(HtmlElem _ attrs _) =
  ( lookup "jsuid" attrs
  , extractReplyForPrompt [node]
  , extractAssistantMarkdown node
  )
parseStandaloneSubtree _ _ = (Nothing, Nothing, Nothing)


-- | Extract user prompt from the user half of a turn.
extractUserPrompt :: [HtmlNode] -> Maybe Text
extractUserPrompt nodes =
  firstNonEmptyText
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


-- | Extract user prompt from <h3 class="iMqumd">AI Mode reply for ...</h3> inside Zkbeff/aimc.
extractReplyForPrompt :: [HtmlNode] -> Maybe Text
extractReplyForPrompt nodes =
  case findFirst isReplyHeading nodes of
    Just hNode ->
      let raw = T.strip (plainTextFromNode hNode)
          low = T.toLower raw
       in case T.stripPrefix "ai mode reply for " low of
            Just _ ->
              let prompt = T.strip (T.drop (T.length ("AI Mode reply for " :: Text)) raw)
               in if T.null prompt then Nothing else Just prompt
            Nothing -> Nothing
    Nothing -> Nothing
  where
    isReplyHeading (HtmlElem t a _) =
      t `elem` ["h2", "h3"] && hasClass "iMqumd" a
    isReplyHeading _ = False


plainTextFromNode :: HtmlNode -> Text
plainTextFromNode node =
  case pruneNoise False node of
    Nothing -> renderInlines [node]
    Just clean -> renderInlines [clean]


extractAssistantMarkdown :: HtmlNode -> Maybe Text
extractAssistantMarkdown aimcNode =
  let mainCols =
        findTopMost
          (\n -> isElemAttr "data-container-id" "main-col" n || isElemAttr "jsname" "KFl8ub" n)
          [aimcNode]
      targetNodes = if null mainCols then [aimcNode] else mainCols
      prunedTargets = mapMaybe (pruneNoise True) targetNodes
      bodyMd = T.strip (T.intercalate "\n\n" (concatMap (renderBlock 0) prunedTargets))
      sourcesMd =
        if includeCitedSources
          then renderSourcesSection (extractSidebarSources [aimcNode])
          else ""
      combined = combineBodyAndSources bodyMd sourcesMd
   in if T.null bodyMd then Nothing else Just combined
  where
    isElemAttr k v (HtmlElem _ a _) = attrEq k v a
    isElemAttr _ _ _ = False


-- | Recover assistant prose + cited sources from progressive /async/folif HTML chunks
-- where content blocks sit outside the initial empty main-col placeholder.
extractStreamedWireMarkdown :: [HtmlNode] -> [HtmlNode] -> Maybe Text
extractStreamedWireMarkdown allRoots candidateRoots =
  let prunedRoots = mapMaybe (pruneNoise True) candidateRoots
      semanticBlocks = findTopMost isAiContentBlock prunedRoots
      bodyMd = T.strip (T.intercalate "\n\n" (concatMap (renderBlock 0) semanticBlocks))
      sourcesMd =
        if includeCitedSources
          then renderSourcesSection (extractSidebarSources allRoots)
          else ""
      combined = combineBodyAndSources bodyMd sourcesMd
   in if T.null bodyMd then Nothing else Just combined
  where
    isAiContentBlock node@(HtmlElem tag attrs _) =
      attrEq "data-container-id" "main-col" attrs
        || attrEq "jsname" "KFl8ub" attrs
        || hasClass "n6owBd" attrs
        || hasClass "T286Pc" attrs
        || hasClass "otQkpb" attrs
        || isHeadingNode node
        || tag `elem` ["p", "ul", "ol", "pre", "table", "blockquote"]
    isAiContentBlock _ = False


combineBodyAndSources :: Text -> Text -> Text
combineBodyAndSources bodyMd sourcesMd
  | T.null bodyMd = ""
  | T.null sourcesMd = bodyMd
  | otherwise = T.strip (bodyMd <> "\n\n" <> sourcesMd)


-- | Extract unique (Title, URL) pairs from corroboration cards (data-crb-el="kXllB").
extractSidebarSources :: [HtmlNode] -> [(Text, Text)]
extractSidebarSources searchRoots =
  let cards = findAll isSourceCard searchRoots
   in dedupByUrl (mapMaybe parseCard cards)
  where
    isSourceCard (HtmlElem _ a _) = attrEq "data-crb-el" "kXllB" a
    isSourceCard _ = False

    parseCard card =
      case findFirst isHttpLink [card] of
        Just (HtmlElem _ aAttrs _) -> do
          rawHref <- lookup "href" aAttrs
          let href = cleanGoogleHref rawHref
          let ariaTitle = T.strip <$> lookup "aria-label" aAttrs
              domTitle = (\n -> renderInlines [n]) <$> findFirst isTitleDiv [card]
              title =
                case filter (not . T.null) (map (fromMaybe "") [ariaTitle, domTitle]) of
                  (t : _) -> sanitizeChars t
                  [] -> href
          pure (title, href)
        _ -> Nothing

    isHttpLink (HtmlElem "a" a _) =
      case cleanGoogleHref <$> lookup "href" a of
        Just h -> "http://" `T.isPrefixOf` h || "https://" `T.isPrefixOf` h
        Nothing -> False
    isHttpLink _ = False

    isTitleDiv (HtmlElem _ a _) = hasClass "gpZmoc" a
    isTitleDiv _ = False

    dedupByUrl =
      reverse
        . foldl' (\acc item@(_, u) -> if any (\(_, u0) -> u0 == u) acc then acc else item : acc) []


renderSourcesSection :: [(Text, Text)] -> Text
renderSourcesSection [] = ""
renderSourcesSection items =
  T.intercalate "\n" $
    ["#### Sources", ""]
      <> ["- [" <> escapeMdLinkLabel title <> "](" <> url <> ")" | (title, url) <- items]
  where
    escapeMdLinkLabel = T.replace "]" "\\]" . T.replace "[" "\\["


cleanGoogleHref :: Text -> Text
cleanGoogleHref raw =
  let h = T.strip raw
   in if "/url?" `T.isPrefixOf` h
        || "https://www.google.com/url?" `T.isPrefixOf` h
        || "https://google.com/url?" `T.isPrefixOf` h
        then
          fromMaybe h $
            firstNonEmptyText
              [ extractUrlQueryParam "q" h
              , extractUrlQueryParam "url" h
              ]
        else h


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
    || isJust (lookup "data-crb-el" attrs)
    || attrEq "data-container-id" "rhs-col" attrs
    || attrEq "data-subtree" "aimfl" attrs
    || (dropA11y && hasClass "iMqumd" attrs)
    || any (`hasClass` attrs) uiNoiseClasses
    || hasCitationSuuid attrs
    || hasToolbarXid attrs
    || hasUiRole attrs
  where
    uiNoiseClasses =
      [ "Wg1cdb" -- inline citation pills
      , "NMq1me" -- citation chip anchor/button wrapper
      , "Ioqnib" -- corroboration sidebar list item
      , "hJYS7c" -- corroboration sidebar list
      , "RkJvxe" -- copy toast status
      , "UrecDd" -- thumbs up/down feedback bar
      , "YOTKvb" -- more-options menu
      , "KmyaV"  -- "N sites" footer pill
      , "tHaXU"  -- hover tooltip popups ("Copy", "Copied", "Share")
      ]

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

htmlTagsToMarkdown :: [Tag Text] -> Text
htmlTagsToMarkdown tags =
  let nodes = mapMaybe (pruneNoise True) (buildHtmlTree tags)
   in T.strip (T.intercalate "\n\n" (concatMap (renderBlock 0) nodes))


isHeadingNode :: HtmlNode -> Bool
isHeadingNode (HtmlElem tag attrs _) =
  tag `elem` ["h1", "h2", "h3", "h4", "h5", "h6"]
    || attrEq "role" "heading" attrs
    || hasClass "otQkpb" attrs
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
   in max 3 (min 6 (fromMaybe 3 rawLevel))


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
  let s = T.strip (cleanInlineText txt)
   in [s | not (T.null s)]
renderBlock depth node@(HtmlElem tag attrs kids)
  | Just tex <- extractBlockLatex tag attrs kids =
      ["$$\n" <> tex <> "\n$$"]
  | isHeadingNode node =
      let lvl = headingLevel tag attrs
          hashes = T.replicate lvl "#"
          title = renderInlines kids
       in [hashes <> " " <> title | not (T.null title)]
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


extractLatexAnnotation :: [(Text, Text)] -> [HtmlNode] -> Maybe Text
extractLatexAnnotation attrs kids =
  firstNonEmptyText
    [ lookup "data-tex" attrs
    , lookup "data-latex" attrs
    , fmap extractRaw (findFirst isTexAnnotation kids)
    ]
  where
    isTexAnnotation (HtmlElem "annotation" a _) =
      maybe False ("tex" `T.isInfixOf`) (T.toLower <$> lookup "encoding" a)
    isTexAnnotation _ = False

    extractRaw (HtmlText t) = t
    extractRaw (HtmlElem _ _ ks) = T.concat (map extractRaw ks)


extractBlockLatex :: Text -> [(Text, Text)] -> [HtmlNode] -> Maybe Text
extractBlockLatex tag attrs kids
  | (tag == "math" && attrEq "display" "block" attrs) || hasClass "katex-display" attrs =
      extractLatexAnnotation attrs kids
  | otherwise = Nothing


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
      langFromAttrs as
        `orMaybe` (findFirst isCodeElem ks >>= \(HtmlElem _ ca _) -> langFromAttrs ca)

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
      rendered = mapMaybe id (zipWith (renderListItem depth) markers liNodes)
   in T.intercalate "\n" rendered
  where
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
        ((_, firstTxt) : rest) ->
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
      | tag == "math" || hasClass "katex" attrs
      , Just tex <- extractLatexAnnotation attrs kids =
          "$" <> T.strip tex <> "$"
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
      href = maybe "" cleanGoogleHref (lookup "href" attrs)
      badHref =
        T.null href
          || "javascript:" `T.isPrefixOf` T.toLower href
          || "#" `T.isPrefixOf` href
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
-- Multi-Frame Turn Reconciliation (Wire + DOM Snapshots)
-- ============================================================================

-- | Reconcile turns across incremental wire responses and hydrated DOM snapshots
-- within a session, upgrading partial/streaming replies in-place while keeping
-- repeated prompts with genuinely different answers as distinct turns.
mergeSnapshotTurns :: [[CapturedTurn]] -> [CapturedTurn]
mergeSnapshotTurns = foldl' mergeOneFrame []
  where
    mergeOneFrame :: [CapturedTurn] -> [CapturedTurn] -> [CapturedTurn]
    mergeOneFrame existing snap = fst (foldl' step (existing, []) snap)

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
            case cand.ctId of
              Just cid | isResponseScopedId cid ->
                fst <$> find (\(_, t) -> t.ctId == Just cid) unmatched
              _ -> Nothing
          byPromptAndCompatReply =
            case cand.ctUser of
              Just u | not (T.null (normalizeCompare u)) ->
                fst
                  <$> find
                    (\(_, t) -> sameNormalizedPrompt (Just u) t.ctUser && compatibleReplies t.ctAssistant cand.ctAssistant)
                    unmatched
              _ -> Nothing
          byReplyOverlap =
            case cand.ctAssistant of
              Just a | not (T.null (normalizeCompare a)) ->
                fst
                  <$> find
                    (\(_, t) -> (isNothing cand.ctUser || isNothing t.ctUser) && sameReplyContent t.ctAssistant (Just a))
                    unmatched
              _ -> Nothing
       in byId `firstJust` byPromptAndCompatReply `firstJust` byReplyOverlap

    isResponseScopedId cid = "_" `T.isInfixOf` cid && T.length cid >= 5

    normalizeCompare = T.toLower . T.unwords . T.words . sanitizeChars

    sameNormalizedPrompt (Just a) (Just b) = normalizeCompare a == normalizeCompare b
    sameNormalizedPrompt _ _ = False

    -- Compatible if either side is still awaiting its reply, or if both replies
    -- share the same opening content (streaming growth or wire vs hydrated DOM).
    compatibleReplies Nothing _ = True
    compatibleReplies _ Nothing = True
    compatibleReplies ma mb = sameReplyContent ma mb

    sameReplyContent (Just a) (Just b) =
      let na = normalizeCompare a
          nb = normalizeCompare b
          prefixLen = min 80 (min (T.length na) (T.length nb))
       in not (T.null na)
            && not (T.null nb)
            && ( na == nb
                   || na `T.isPrefixOf` nb
                   || nb `T.isPrefixOf` na
                   || (prefixLen >= 30 && T.take prefixLen na == T.take prefixLen nb)
               )
    sameReplyContent _ _ = False

    firstJust (Just x) _ = Just x
    firstJust Nothing y = y


mergeTurnPair :: CapturedTurn -> CapturedTurn -> CapturedTurn
mergeTurnPair old new =
  let pickLonger (Just a) (Just b) = if T.length b >= T.length a then Just b else Just a
      pickLonger (Just a) Nothing = Just a
      pickLonger Nothing (Just b) = Just b
      pickLonger Nothing Nothing = Nothing
      bestAssistant = pickLonger old.ctAssistant new.ctAssistant
      stamp =
        if bestAssistant /= old.ctAssistant
          then new.ctTimestamp
          else old.ctTimestamp
   in CapturedTurn
        { ctId = if isJust new.ctId then new.ctId else old.ctId
        , ctTimestamp = stamp
        , ctUser = pickLonger old.ctUser new.ctUser
        , ctAssistant = bestAssistant
        }


deduplicateTurns :: [Turn] -> [Turn]
deduplicateTurns = reverse . foldl' step []
  where
    step seen t
      | any (\s -> turnRole s == turnRole t && turnMarkdown s == turnMarkdown t) seen = seen
      | otherwise = t : seen


-- ============================================================================
-- Docimp Markdown Output Renderer (Single & Multi-Session)
-- ============================================================================

renderSessionsMarkdown :: [CaptureFrame] -> [ConversationSession] -> Text
renderSessionsMarkdown frames [] =
  let firstTs = case frames of
        (f : _) -> f.ts
        [] -> ""
   in T.unlines
        [ "---"
        , "source: google-ai-mode"
        , "session_count: 0"
        , "captured_at: " <> firstTs
        , "turn_count: 0"
        , "---"
        , ""
        , "# AI Mode Conversation"
        , ""
        , "_No Google Search AI Mode conversation turns were found in this capture file._"
        ]
renderSessionsMarkdown _ [single] =
  let header =
        T.unlines
          [ "---"
          , "source: google-ai-mode"
          , "session_id: " <> single.csSessionId
          , "captured_at: " <> single.csCapturedAt
          , "turn_count: " <> T.pack (show (length single.csTurns))
          , "---"
          , ""
          ]
   in header <> renderOneSessionBody single <> "\n"
renderSessionsMarkdown _ sessions@(firstSession : _) =
  let totalTurns = sum (map (length . csTurns) sessions)
      sidsYaml = "[" <> T.intercalate ", " (map csSessionId sessions) <> "]"
      header =
        T.unlines
          [ "---"
          , "source: google-ai-mode"
          , "session_id: " <> firstSession.csSessionId
          , "session_ids: " <> sidsYaml
          , "session_count: " <> T.pack (show (length sessions))
          , "captured_at: " <> firstSession.csCapturedAt
          , "turn_count: " <> T.pack (show totalTurns)
          , "---"
          , ""
          ]
      sessionBlocks = map renderOneSessionBody sessions
   in header <> T.intercalate "\n\n===\n\n" sessionBlocks <> "\n"


renderOneSessionBody :: ConversationSession -> Text
renderOneSessionBody sess =
  let title = "# AI Mode Conversation (" <> sess.csSessionId <> ")\n\n"
      turnBlocks = zipWith renderTurn [1 :: Int ..] sess.csTurns
   in title <> T.intercalate "\n\n---\n\n" turnBlocks


-- | Legacy renderer kept for external callers passing flat [Turn] lists.
renderDocimpMarkdown :: [CaptureFrame] -> [Turn] -> Text
renderDocimpMarkdown frames turns =
  let sid = case frames of
        (f : _) -> f.sessionId
        [] -> "unknown-session"
      firstTs = case frames of
        (f : _) -> f.ts
        [] -> ""
   in renderSessionsMarkdown
        frames
        [ConversationSession sid firstTs turns | not (null turns)]


renderTurn :: Int -> Turn -> Text
renderTurn idx turn =
  let heading = case turn.turnRole of
        UserTurn -> "## Turn " <> T.pack (show idx) <> " — User"
        AssistantTurn -> "## Turn " <> T.pack (show idx) <> " — Assistant"
   in T.unlines [heading, "", turn.turnMarkdown]