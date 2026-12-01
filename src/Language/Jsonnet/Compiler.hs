-- |
-- Module                  : Language.Jsonnet.Compiler
-- Copyright               : (c) 2020-2026 Alexandre Moreno
-- SPDX-License-Identifier : BSD-3-Clause OR Apache-2.0
-- Maintainer              : Alexandre Moreno <alexmorenocano@gmail.com>
-- Stability               : experimental
-- Portability             : non-portable
module Language.Jsonnet.Compiler (
    compileModule,
    compileThrow
) where

import Control.Monad.Except (MonadError)
import Data.Text (Text)

import Language.Jsonnet.Check (check)
import Language.Jsonnet.Core (Core, resolve)
import Language.Jsonnet.Desugar ( desugar )
import Language.Jsonnet.Error ( Error )
import Language.Jsonnet.Parser (parse)
import Control.Monad.Catch (MonadThrow, throwM)

compileModule :: MonadError Error m => FilePath -> Text -> m Core
compileModule path content = do
    expr <- parse path content
    check expr
    let core = (resolve (desugar expr))
    pure core

compileThrow :: MonadThrow m => FilePath -> Text -> m Core
compileThrow  fp = either throwM pure . compileModule fp
