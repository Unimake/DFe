using System;
using System.Net;
#if INTEROP
using System.Runtime.InteropServices;
#endif

namespace Unimake.Business.DFe.Servicos.AACBS
{
    /// <summary>Falha OAuth da autenticação auxiliar que impede a execução de um serviço AACBS.</summary>
#if INTEROP
    [ComVisible(false)]
#endif
    public sealed class AACBSAutenticacaoException : InvalidOperationException
    {
        /// <summary>Código OAuth padronizado ou null quando o código recebido não pertence à lista permitida.</summary>
        public string CodigoOAuth { get; }

        /// <summary>Status HTTP recebido do emissor de token, independente do status da operação fiscal.</summary>
        public HttpStatusCode HttpStatusCode { get; }

        internal AACBSAutenticacaoException(string codigoOAuth, HttpStatusCode httpStatusCode)
            : base("AACBS: autenticação sem token Bearer utilizável.")
        {
            switch (codigoOAuth)
            {
                case "invalid_request":
                case "invalid_client":
                case "invalid_grant":
                case "unauthorized_client":
                case "unsupported_grant_type":
                case "invalid_scope":
                    CodigoOAuth = codigoOAuth;
                    break;
            }

            HttpStatusCode = httpStatusCode;
        }
    }
}
