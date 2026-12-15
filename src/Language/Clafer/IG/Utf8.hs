{-
 Copyright (C) 2026 Michal Antkiewicz <http://gsd.uwaterloo.ca>

 Permission is hereby granted, free of charge, to any person obtaining a copy of
 this software and associated documentation files (the "Software"), to deal in
 the Software without restriction, including without limitation the rights to
 use, copy, modify, merge, publish, distribute, sublicense, and/or sell copies
 of the Software, and to permit persons to whom the Software is furnished to do
 so, subject to the following conditions:

 The above copyright notice and this permission notice shall be included in all
 copies or substantial portions of the Software.

 THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
 IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
 FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
 AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
 LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
 OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
 SOFTWARE.
-}
-- | The files that claferIG reads and writes, such as Alloy solutions and saved instances,
--   are UTF-8 whatever the locale, as clafer's model files are: under @LANG=C@, GHC's
--   default encoding is ASCII.
module Language.Clafer.IG.Utf8 (readFileUtf8, writeFileUtf8) where

import System.IO

-- | The whole text of a UTF-8 file, without a byte order mark if it starts with one.
readFileUtf8 :: FilePath -> IO String
readFileUtf8 path = withFile path ReadMode $ \h -> do
  hSetEncoding h utf8_bom
  text <- hGetContents h
  length text `seq` return text

-- | Writes a text to a file in UTF-8.
writeFileUtf8 :: FilePath -> String -> IO ()
writeFileUtf8 path text = withFile path WriteMode $ \h -> do
  hSetEncoding h utf8
  hPutStr h text
