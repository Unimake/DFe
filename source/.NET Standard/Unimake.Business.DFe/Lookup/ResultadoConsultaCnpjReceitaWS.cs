using System;
#if INTEROP
using System.Runtime.InteropServices;
#endif

namespace Unimake.Business.DFe.Lookup
{
    /// <summary>
    /// Dados cadastrais federais obtidos na API pública da ReceitaWS.
    /// </summary>
#if INTEROP
    [ComVisible(false)]
#endif
    public sealed class ResultadoConsultaCnpjReceitaWS
    {
        /// <summary>
        /// CNPJ consultado, sem máscara.
        /// </summary>
        public string Cnpj { get; internal set; }

        /// <summary>
        /// Razão social da empresa, quando informada.
        /// </summary>
        public string RazaoSocial { get; internal set; }

        /// <summary>
        /// Nome fantasia do estabelecimento, quando informado.
        /// </summary>
        public string NomeFantasia { get; internal set; }

        /// <summary>
        /// Situação cadastral do CNPJ na Receita Federal, quando informada.
        /// </summary>
        public string SituacaoCadastralFederal { get; internal set; }

        /// <summary>
        /// Código CNAE da atividade principal, somente dígitos, quando informado.
        /// </summary>
        public string CnaePrincipal { get; internal set; }

        /// <summary>
        /// Endereço do estabelecimento, quando informado.
        /// </summary>
        public EnderecoPessoa Endereco { get; internal set; }

        /// <summary>
        /// Data e hora da última atualização dos dados na ReceitaWS, quando informadas.
        /// </summary>
        public DateTimeOffset? UltimaAtualizacao { get; internal set; }
    }
}
