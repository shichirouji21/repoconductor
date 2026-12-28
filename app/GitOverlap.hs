{-# LANGUAGE OverloadedStrings #-}

-- | Additional local stores a Git job can write. Keep the evidence for
-- revalidation even when two spellings lead to the same scheduling key.
module GitOverlap (Overlap, Reached(..), keys, recursive, recursiveWith, receivers) where

import Control.Exception (IOException, bracket, catch)
import Control.Monad (forM, unless, when)
import Control.Monad.Except (ExceptT(..), runExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import Data.Char (digitToInt, isHexDigit)
import Data.List (nub, sort)
import qualified Data.Set as Set
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Ptr (castPtr)
import System.Directory (listDirectory)
import System.FilePath ((</>), dropTrailingPathSeparator, isAbsolute, splitDirectories)
import System.Posix.Files (fileSize, getFdStatus, getFileStatus, getSymbolicLinkStatus, isDirectory, isRegularFile, isSymbolicLink)
import System.Posix.IO (closeFd, fdReadBuf)
import Capture (MachineFormat(OpaqueFacts))
import Dashboard (RepoAction(..))
import GitBinding (Binding, adminPath, commonPath, gitDirectory, inputs, pathReply, snapshot, store, validate)
import OS (Presence(..), pathPresence)
import qualified Exclusions as X
import Publish.Git (Git, exclusions, asking, askingConfigValidated, fileName)
import Publish.Model (Address, Trouble)
import Publish.Parse (parseStagedPaths)
import Tags.Format (Stamp)
import qualified Tags.Native as Native

data Overlap = Overlap Bool [Evidence] deriving Eq

data Evidence = Repository FilePath Binding | Tree FilePath Stamp [FilePath] deriving Eq

keys :: Overlap -> Set.Set Stamp
keys (Overlap _ evidence) = Set.fromList [store binding | Repository _ binding <- evidence]

type Check = ExceptT Trouble IO

-- Filesystem errors can contain the address, even in an exception message.
checked :: Check a -> IO (Either Trouble a)
checked action = runExceptT action `catch` failed
  where
    failed :: IOException -> IO (Either Trouble a)
    failed _ = return (Left "Cannot verify the local Git directories this action may change")

admit :: X.Rules -> FilePath -> Check ()
admit rules path = ExceptT (either (Left . C.pack) Right <$> X.permitFile rules X.FollowLink path)

present :: X.Rules -> FilePath -> Check Bool
present rules path = admit rules path >> liftIO (pathPresence path) >>= \answer -> case answer of
  Present -> return True
  Absent -> return False
  Unknown _ -> throwError "Cannot check a possible local Git directory"

exactPath :: B.ByteString -> Check FilePath
exactPath bytes = do
  when (B.null bytes || B.elem 0 bytes) (throwError "Invalid local Git path")
  liftIO (fileName bytes) >>= maybe (throwError "Cannot use a local Git path exactly in this locale") return

collect :: [a] -> (a -> Check [Evidence]) -> Check [Evidence]
collect items visit = concat <$> mapM visit items

-- Fetch can recurse on demand even without an explicit request. Pull can
-- also check out a new tree, as can Switch when submodule.recurse is on.
-- Do not infer the contents of the incoming tree from the current index.
recursive :: Git -> FilePath -> RepoAction -> IO (Either Trouble Overlap)
recursive how top action = fmap fst <$> recursiveWith (const (return ())) how top action

-- | What a job can make Git contact besides the selected repository: the stores of its submodules, and the repositories
-- in the working tree that a new commit could turn into submodules. No Git is started for one that is not a submodule yet.
data Reached = Reached { submodules :: [Binding], possible :: [Binding] }

-- | The caller can ask Git about these stores. Everything found before is compared once more after that.
recursiveWith :: (Reached -> Check a) -> Git -> FilePath -> RepoAction -> IO (Either Trouble (Overlap, a))
recursiveWith consult how top action = checked $ do
  checkout <- case action of
    Fetch -> return False
    _ -> ExceptT (askingConfigValidated OpaqueFacts how top ["--type=bool", "--get", "submodule.recurse"] False boolean)
  let fetch = case action of
        Fetch -> True
        Pull -> True
        _ -> False
  if fetch || checkout then do
    binding <- ExceptT (snapshot rules top)
    (observed, found, recheck) <- inspect checkout Set.empty top binding
    answer <- consult found
    -- Revalidate every earlier member after the last child's Git queries.
    -- No further Git command runs between this check and dispatch.
    recheck
    return (Overlap checkout observed, answer)
  else (,) (Overlap False []) <$> consult (Reached [] [])
  where
    rules = exclusions how
    boolean "true\n" = Right True
    boolean "false\n" = Right False
    boolean _ = Left "Git returned an invalid recursion setting"

    inspect checkout ancestors directory binding = do
      path <- enter rules ancestors binding
      beforeInputs <- ExceptT (inputs rules binding)
      dormant <- modules rules path binding
      let verify = do
            checkAgain directory binding
            afterInputs <- ExceptT (inputs rules binding)
            actual <- modules rules path binding
            unless (beforeInputs == afterInputs && dormant == actual) (throwError "Git submodule membership changed")
      bare <- ExceptT (asking how directory ["rev-parse", "--is-bare-repository"])
      case bare of
        "true\n" -> return (dormant, Reached (bindings dormant) [], verify)
        "false\n" -> do
          -- Fetch is also allowed when core.worktree is elsewhere.
          root <- ExceptT (asking how directory ["rev-parse", "--show-toplevel"])
          work <- either throwError exactPath (pathReply root)
          unless (isAbsolute work) (throwError "Git did not give an absolute working tree path")
          admit rules work
          before <- liftIO (Native.fingerprint work)
          listing <- ExceptT (asking how directory ["ls-files", "--stage", "-z", "--full-name"])
          links <- either throwError (mapM exactPath) (gitlinks listing)
          children <- forM links $ \link -> do
            child <- below rules work (splitDirectories link)
            populated <- present rules (child </> ".git")
            let sameEntry = do
                  actual <- below rules work (splitDirectories link)
                  there <- present rules (actual </> ".git")
                  unless (there == populated) (throwError "A submodule changed during discovery")
            if not populated then return ([],[],sameEntry) else do
              nested <- ExceptT (snapshot rules child)
              ExceptT (validate how child nested)
              (rest,below',revisit) <- inspect False path child nested
              checkAgain child nested
              return (Repository child nested : rest, nested : submodules below', sameEntry >> revisit)
          extra <- if checkout then incoming rules path work else return []
          let revisit = do
                admit rules work
                after <- liftIO (Native.fingerprint work)
                unless (before == after) (throwError "A submodule working tree changed during discovery")
                when checkout $ do
                  now <- incoming rules path work
                  unless (extra == now) (throwError "Incoming submodule targets changed")
                mapM_ (\(_,_,again) -> again) children
                verify
          return ( Tree work before links : dormant ++ concat [evidence | (evidence,_,_) <- children] ++ extra
                 , Reached (bindings dormant ++ concat [nested | (_,nested,_) <- children]) (bindings extra), revisit )
        _ -> throwError "Git did not say whether this repository has a working tree"

    bindings evidence = [binding | Repository _ binding <- evidence]

    checkAgain directory expected = do
      current <- ExceptT (snapshot rules directory)
      unless (current == expected) (throwError "A submodule changed during discovery")

-- The same index grammar as publication readback. The mode is part of the
-- fixed header, before the tab. A pathname can itself contain tabs and LF.
gitlinks :: B.ByteString -> Either Trouble [B.ByteString]
gitlinks listing = do
  names <- parseStagedPaths listing
  let records = zip (B.split 0 listing) names
      validName = all (`notElem` ["", ".", "..", ".git"]) . C.split '/'
  unless (all validName names) (Left "Invalid path in Git index")
  when (any (B.isPrefixOf "040000 " . fst) records) (Left "Cannot inspect an unexpanded sparse directory")
  return (Set.toAscList (Set.fromList [name | (entry, name) <- records, "160000 " `B.isPrefixOf` entry]))

-- Walk components individually. A symbolic link in the middle must not
-- turn a tracked submodule path into a search outside its working tree.
below :: X.Rules -> FilePath -> [FilePath] -> Check FilePath
below _ root [] = return root
below rules root (name:rest) = do
  let child = root </> name
  exists <- present rules child
  when exists (noLink rules child)
  below rules child rest

noLink :: X.Rules -> FilePath -> Check ()
noLink rules path = do
  admit rules path
  linked <- liftIO (isSymbolicLink <$> getSymbolicLinkStatus path)
  when linked (throwError "Cannot safely follow a link in submodule storage")

-- Only recursive checkout needs this walk. Look for existing repositories
-- that a newly introduced gitlink could activate. Never run Git in an
-- unindexed directory or descend through a symbolic link.
incoming :: X.Rules -> Set.Set Stamp -> FilePath -> Check [Evidence]
incoming rules ancestors root = do
  admit rules root
  names <- liftIO (sort <$> listDirectory root)
  collect (filter (/= ".git") names) $ \name -> do
    let child = root </> name
    directory <- liftIO (isDirectory <$> getSymbolicLinkStatus child)
    if not directory then return [] else do
      admit rules child
      found <- present rules (child </> ".git")
      if not found then incoming rules ancestors child else do
        binding <- ExceptT (snapshot rules child)
        path <- enter rules ancestors binding
        stored <- modules rules path binding
        nested <- incoming rules path child
        return (Repository child binding : stored ++ nested)

enter :: X.Rules -> Set.Set Stamp -> Binding -> Check (Set.Set Stamp)
enter rules ancestors binding = do
  admit rules (adminPath binding)
  stamp <- liftIO (Native.fingerprint (adminPath binding))
  when (Set.member stamp ancestors) (throwError "Cycle in submodule storage")
  return (Set.insert stamp ancestors)

-- Git can still reach a deinitialized module. A name can span several
-- directories. Stop walking at a repository and inspect only its modules.
-- Other programs leave files of their own in between, which hold no store.
-- A store that is unfinished or damaged is not taken for one of these.
modules :: X.Rules -> Set.Set Stamp -> Binding -> Check [Evidence]
modules rules ancestors binding = collect (nub [adminPath binding, commonPath binding]) $ \base -> do
  let directory = base </> "modules"
  exists <- present rules directory
  if exists then noLink rules directory >> walk directory else return []
  where
    walk directory = do
      admit rules directory
      names <- liftIO (sort <$> listDirectory directory)
      entries <- forM names $ \name -> do
        noLink rules (directory </> name)
        (,) name <$> kindOf rules (directory </> name)
      when (unfinished entries) (throwError "Cannot use an unfinished submodule directory")
      collect entries $ \(name,kind) -> do
        let child = directory </> name
        case kind of
          File -> return []
          Folder -> walk child
          Admin -> do
            nested <- ExceptT (gitDirectory rules child)
            path <- enter rules ancestors nested
            rest <- modules rules path nested
            return (Repository child nested : rest)
    unfinished entries = any (`elem` entries) [(name,File) | name <- ["config","description","packed-refs","HEAD.lock"]] ||
      all (`elem` entries) [("objects",Folder),("refs",Folder)]

data Entry = Admin | Folder | File deriving Eq

isAdmin :: X.Rules -> FilePath -> Check Bool
isAdmin rules path = (== Admin) <$> kindOf rules path

-- A possible bare Git directory or a gitfile. A working tree is tested
-- separately by its own .git entry.
kindOf :: X.Rules -> FilePath -> Check Entry
kindOf rules path = do
  admit rules path
  status <- liftIO (getFileStatus path)
  if isDirectory status then do
    let headPath = path </> "HEAD"
    found <- present rules headPath
    admin <- if found then liftIO (not . isDirectory <$> getSymbolicLinkStatus headPath) else return False
    return (if admin then Admin else Folder)
  else if isRegularFile status then liftIO $ fmap (\gitfile -> if gitfile then Admin else File) $ do
    -- A plain file beside a repository named NAME.git does not make
    -- NAME an alternative receiver. Inspect just the gitfile prefix.
    resolved <- Native.realPath path
    X.require rules resolved
    bracket (Native.openInput resolved) closeFd $ \fd -> do
      opened <- getFdStatus fd
      unless (isRegularFile opened) (fail "Expected a regular file")
      if fileSize opened < 8 then return False else allocaBytes 8 $ \buffer -> do
        readCount <- fdReadBuf fd buffer 8
        unless (readCount == 8) (fail "Short read of gitfile prefix")
        (== "gitdir: ") <$> B.packCStringLen (castPtr buffer, 8)
  else throwError "Unexpected entry in local Git storage"

-- The caller intersects these keys with the selected stores. Two senders
-- with a common remote alone must not become one scheduling group.
receivers :: X.Rules -> FilePath -> [Address] -> IO (Either Trouble Overlap)
receivers rules directory addresses = checked $ do
  when (null addresses) (throwError "Git did not name a push destination")
  Overlap False <$> collect addresses (\address -> case local address of
    Left why -> throwError why
    Right Nothing -> return []
    Right (Just bytes) -> do
      path <- exactPath bytes
      let base = dropTrailingPathSeparator (directory </> path)
      -- Native receive-pack also tries shorthand names. Check every
      -- plausible spelling, including both worktrees and bare receivers.
      collect [base, base ++ ".git"] $ \candidate -> do
        exists <- present rules candidate
        if not exists then return [] else do
          folder <- liftIO (isDirectory <$> getFileStatus candidate)
          work <- if folder then present rules (candidate </> ".git") else return False
          direct <- isAdmin rules candidate
          collect ([candidate </> ".git" | work] ++ [candidate | direct]) $ \target -> do
            answer <- liftIO (gitDirectory rules target)
            case answer of
              Left _ -> throwError "Cannot determine a local push destination"
              Right binding -> return [Repository target binding])

-- The addresses here are Git's own expanded push URLs. A colon before
-- the first slash denotes a transport (including scp syntax). Only file
-- URLs are decoded. Percent signs in ordinary pathnames are literal.
local :: Address -> Either Trouble (Maybe B.ByteString)
local address
  | B.null address || C.any (`elem` ("\r\n\0" :: String)) address = invalid
  | Just uri <- B.stripPrefix "file://" address = do
      decoded <- B.pack <$> unescape (C.unpack uri)
      let path = C.dropWhile (/= '/') decoded
      if B.null path || "/~" `B.isPrefixOf` path then invalid else Right (Just path)
  | "file:" `B.isPrefixOf` address = invalid
  | C.elem ':' (C.takeWhile (/= '/') address) = Right Nothing
  | "~" `B.isPrefixOf` address = invalid
  | otherwise = Right (Just address)
  where
    invalid :: Either Trouble a
    invalid = Left "Cannot determine a local push destination exactly"
    unescape [] = Right []
    unescape ('%':a:b:rest)
      | isHexDigit a && isHexDigit b && (a,b) /= ('0','0') =
          (fromIntegral (16 * digitToInt a + digitToInt b) :) <$> unescape rest
    unescape ('%':_) = invalid
    unescape (c:rest) = (fromIntegral (fromEnum c) :) <$> unescape rest
