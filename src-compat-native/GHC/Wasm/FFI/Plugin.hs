{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE PartialTypeSignatures #-}
{-# LANGUAGE RecordWildCards #-}
{-# OPTIONS_GHC -Wno-partial-fields #-}

{-
Copyright 2024 Hiromi ISHII

Redistribution and use in source and binary forms, with or without
modification, are permitted provided that the following conditions are met:

1.  Redistributions of source code must retain the above copyright notice, this
    list of conditions and the following disclaimer.

2.  Redistributions in binary form must reproduce the above copyright notice,
    this list of conditions and the following disclaimer in the documentation
    and/or other materials provided with the distribution.

3.  Neither the name of the copyright holder nor the names of its contributors
    may be used to endorse or promote products derived from this software
    without specific prior written permission.

THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS "AS IS" AND
ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE IMPLIED
WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE ARE
DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT HOLDER OR CONTRIBUTORS BE LIABLE FOR
ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES
(INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES;
LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND ON
ANY THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT
(INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE OF THIS
SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.
-}

module GHC.Wasm.FFI.Plugin (plugin) where

#if __GLASGOW_HASKELL__ >= 914
import Data.List.NonEmpty (NonEmpty ((:|)))
#endif
import GHC.Data.StringBuffer (stringToStringBuffer)
import GHC.Driver.Config.Parser (initParserOpts)
import GHC.Hs
import GHC.Parser
import GHC.Parser.Lexer (P, ParseResult (..), initParserState, unP)
import GHC.Parser.PostProcess (ECP (..), PV, runPV)
import GHC.Plugins hiding ((<>))
import qualified GHC.Types.Fixity as LF
import GHC.Types.ForeignCall (CCallConv (JavaScriptCallConv), CExportSpec (..))
import Prelude

plugin :: Plugin
plugin =
  defaultPlugin
    { pluginRecompile = purePlugin
    , parsedResultAction = const rewriteJSFFI
    }

rewriteJSFFI :: ModSummary -> ParsedResult -> Hsc ParsedResult
rewriteJSFFI _ms pr = do
  flags <- getDynFlags
  pure $
    pr
      { parsedResultModule =
          pr.parsedResultModule
            { hpm_module =
                rewriteModule flags <$> pr.parsedResultModule.hpm_module
            }
      }

rewriteModule :: DynFlags -> HsModule GhcPs -> HsModule GhcPs
rewriteModule flags hsm@HsModule {..} = hsm {hsmodDecls = concatMap go hsmodDecls}
  where
    go :: LHsDecl GhcPs -> [LHsDecl GhcPs]
    go (L _ (ForD _ (ForeignExport _ _ _ (CExport _ (L _ (CExportStatic _ _ JavaScriptCallConv)))))) = []
    go (L loc (ForD _ ci@(ForeignImport _ funName ty (CImport _ (L _ JavaScriptCallConv) _ _ _)))) = generateDummy flags loc ci funName ty
    go x = [x]

parseWith :: P a -> DynFlags -> String -> ParseResult a
parseWith p flags inp =
  unP p $ initParserState (initParserOpts flags) (stringToStringBuffer inp) $ mkRealSrcLoc (mkFastString "<string>") 1 1

parseExp :: DynFlags -> String -> LHsExpr GhcPs
parseExp flags s =
  case parseWith parseExpression flags s of
    POk state e ->
      let e' = e :: ECP
          parser_validator = unECP e' :: PV (LHsExpr GhcPs)
          parser = runPV parser_validator :: P (LHsExpr GhcPs)
       in case unP parser state :: ParseResult (LHsExpr GhcPs) of
            POk _ e'' -> e''
            PFailed _ -> error $ "parse failed: " <> s
    PFailed _ -> error $ "parse failed: " <> s

generateDummy :: DynFlags -> SrcSpanAnnA -> ForeignDecl GhcPs -> GenLocated SrcSpanAnnN RdrName -> GenLocated SrcSpanAnnA (HsSigType GhcPs) -> [GenLocated SrcSpanAnnA (HsDecl GhcPs)]
generateDummy flags loc ffi funName funType =
  let errorBody = parseExp flags $ "error " <> show (showSDoc flags (ppr ffi))
   in map
        (L loc)
        [ SigD NoExtField $ TypeSig noAnn [funName] $ HsWC NoExtField funType
        , ValD NoExtField $
            FunBind NoExtField funName $
              MG
                (Generated OtherExpansion DoPmc)
                ( L
                    noAnn
                    [ noSSA
                        $ Match
                          NoExtField
                          ( FunRhs
                              { mc_fun = funName
                              , mc_fixity = LF.Prefix
                              , mc_strictness = NoSrcStrict
                              , mc_an = noAnn
                              }
                          )
                          (L noAnn [])
                        $ GRHSs
                          { grhssLocalBinds = HsValBinds noAnn $ ValBinds NoAnnSortKey mempty []
                          , grhssGRHSs =
#if __GLASGOW_HASKELL__ >= 914
                              noLocA (GRHS noAnn [] errorBody) :| []
#else
                              [noLocA (GRHS noAnn [] errorBody)]
#endif
                          , grhssExt = EpaComments []
                          }
                    ]
                )
        ]
  where
    noSSA = L noSrcSpanA
