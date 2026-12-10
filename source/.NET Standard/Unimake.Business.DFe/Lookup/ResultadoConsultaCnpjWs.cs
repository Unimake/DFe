using System.Collections.Generic;
#if INTEROP
using System.Runtime.InteropServices;
#endif

namespace Unimake.Business.DFe.Lookup
{
    /// <summary>Dados de uma consulta na API pública do CNPJ.ws.</summary>
#if INTEROP
    [ComVisible(false)]
#endif
    public sealed class ResultadoConsultaCnpjWs
    {
        /// <summary>Dados do estabelecimento consultado.</summary>
        public ResultadoPessoa Cadastro { get; internal set; }

        /// <summary>Código CNAE principal, quando disponível.</summary>
        public string CnaePrincipal { get; internal set; }

        /// <summary>Inscrições que trazem número, UF e situação explícita.</summary>
        public IReadOnlyList<InscricaoEstadualInfo> InscricoesEstaduais { get; internal set; }
    }
}
