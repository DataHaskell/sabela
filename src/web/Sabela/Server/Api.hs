module Sabela.Server.Api (
    FullAPI,
    fullProxy,
) where

import Data.Proxy (Proxy (..))
import Sabela.Web.Routes.Types (SabelaRoutes)
import Servant.API.Generic (ToServantApi)

type FullAPI = ToServantApi SabelaRoutes

fullProxy :: Proxy FullAPI
fullProxy = Proxy
