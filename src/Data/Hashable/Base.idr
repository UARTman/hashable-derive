module Data.Hashable.Base

import Data.Hashable
import Derive.Hashable
import Language.Reflection
import Language.Reflection.Util
import Language.Mk

%default total

%language ElabReflection

%runElab derive "Namespace" [Hashable]
%runElab derive "ModuleIdent" [Hashable]
%runElab derive "VirtualIdent" [Hashable]
%runElab derive "OriginDesc" [Hashable]
Hashable FC where
  hashWithSalt salt _ = salt
-- %runElab derive "FC" [Hashable]
%runElab derive "WithFC" [Hashable]
%runElab derive "NameType" [Hashable]
%runElab derive "PrimType" [Hashable]

export
Hashable Double where
  hashWithSalt salt d = hashWithSalt salt $ show d

%runElab derive "Constant" [Hashable]
%runElab derive "UserName" [Hashable]
%runElab derive "Name" [Hashable]
%runElab derive "NameInfo" [Hashable]
%runElab derive "Count" [Hashable]
%runElab derive "PiInfo" [Hashable]
%runElab deriveIndexed "IsVar" [Hashable]
%runElab derive "LazyReason" [Hashable]
%runElab derive "TotalReq" [Hashable]
%runElab derive "Visibility" [Hashable]
%runElab derive "BuiltinType" [Hashable]

%runElab derive "List1" [Hashable]

%runElab deriveMutual ["BindMode", "UseSide", "DotReason", "TTImp", "IFieldUpdate", "AltType", "FnOpt", "ITy", "DataOpt", "Data", "IField", "Record", "WithFlag", "Clause", "WithDefault", "IClaimData", "Decl"] [Hashable]


