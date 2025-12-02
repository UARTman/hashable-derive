module Derive.Hashable

import public Data.Hashable
import Language.Mk
import Language.Reflection.Util

%default total

%language ElabReflection

%macro %inline
MkName : (t : ty) -> Elab Name
MkName = getMk

export
HashableVis : Visibility -> List Name -> ParamTypeInfo -> Res (List TopLevel)
HashableVis vis nms p = do
  let fun := funName p "hashWithSalt"
  let impl := implName p "Hashable"
  Right
    [ TL (hwsClaim fun p) (hwsDef fun p.info)
    , TL (hashableImplClaim impl p) (hashableImplDef fun impl)
    ]
  where
    hwsClaim : Name -> ParamTypeInfo -> Decl
    hwsClaim fun p =
      simpleClaim vis fun $
        piAll `(Bits64 -> ~(p.applied) -> Bits64) $ allImplicits p "Hashable"
    
    hwsDef : Name -> TypeInfo -> Decl
    hwsDef fun ti =
      def fun $ map clause $ [0 .. length ti.cons] `zip` ti.cons where

        clause : (Nat, Con _ _) -> Clause
        clause (idx, con) = accumArgs unerased (\x => `(~(var fun) salt ~x)) rhs arg con where

          arg : BoundArg 1 Unerased -> TTImp
          -- arg (BA a [x] _) = if unAppAny a.type == var ti.name then `(flip ~(var fun) ~(var x)) else `(flip hashWithSalt ~(var x))
          arg (BA a [x] _) = var x

          rhs : SnocList TTImp -> TTImp
          rhs = foldl (\l, r => `(assert_total $ hashWithSalt ~l ~r)) `(hashWithSalt salt ~(primVal $ BI $ cast idx))
    
    hashableImplClaim : Name -> ParamTypeInfo -> Decl
    hashableImplClaim impl p = implClaimVis vis impl $ implType "Hashable" p

    hashableImplDef : (fun, impl : Name) -> Decl 
    hashableImplDef fun impl = 
      def impl $ pure $ patClause (var impl) (`(~(var $ MkName Hashable) ~(var fun) (~(var fun) defaultSalt)))



export %inline
Hashable : List Name -> ParamTypeInfo -> Res (List TopLevel)
Hashable = HashableVis Public

-- %runElab derive "Namespace" [Hashable]