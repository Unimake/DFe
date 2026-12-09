#if INTEROP
using System.Runtime.InteropServices;
#endif
using System.Globalization;
using System.Xml;
using Unimake.Business.DFe.Utility;
using Unimake.Business.DFe.Xml.NFSe.NACIONAL;
using Unimake.Exceptions;

namespace Unimake.Business.DFe.Servicos.NFSe
{
    /// <summary>
    /// Enviar o XML de NFSe para o webservice
    /// </summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Servicos.NFSe.GerarNfse")]
    [ComVisible(true)]
#endif
    public class GerarNfse : ServicoBase
    {
        internal const string NomeOperacaoJudicial = "GerarNfseIndicativoDecisaoJudicial";

        /// <summary>
        /// Construtor
        /// </summary>
        public GerarNfse() : base() { }

        /// <summary>
        /// Construtor
        /// </summary>
        /// <param name="conteudoXML">Conteúdo do XML que será enviado para o WebService</param>
        /// <param name="configuracao">Objeto "Configuracoes" com as propriedade necessária para a execução do serviço</param>
        public GerarNfse(string conteudoXML, Configuracao configuracao) : this()
        {
            var xmlDoc = new XmlDocument();
            xmlDoc.LoadXml(conteudoXML);

            Inicializar(xmlDoc, configuracao);
        }

        /// <summary>
        /// Construtor
        /// </summary>
        /// <param name="conteudoXML">Conteúdo do XML que será enviado para o WebService</param>
        /// <param name="configuracao">Objeto "Configuracoes" com as propriedade necessária para a execução do serviço</param>
        public GerarNfse(XmlDocument conteudoXML, Configuracao configuracao) : this() => Inicializar(conteudoXML, configuracao);

        /// <summary>
        /// Obtém a tag de configuração correspondente ao serviço de geração solicitado.
        /// </summary>
        /// <returns>Nome da tag do serviço.</returns>
        protected override string ObterNomeTagServico()
        {
            if (GetType() != typeof(GerarNfse))
            {
                return base.ObterNomeTagServico();
            }

            switch (Configuracoes.Servico)
            {
                case Servico.NFSeGerarNfse:
                    return nameof(GerarNfse);

                case Servico.NFSeRecepcionarLoteRps:
                    return "RecepcionarLoteRps";

                case Servico.NFSeRecepcionarLoteRpsSincrono:
                    return "RecepcionarLoteRpsSincrono";

                case Servico.NFSeGerarNfseIndicativoDecisaoJudicial:
                    return NomeOperacaoJudicial;

                case Servico.NFSeEnviarLoteNotas:
                    return "EnviarLoteNotas";

                case Servico.NFSeEnvioLoteRps:
                    return "EnvioLoteRps";

                case Servico.NFSeEnvioRps:
                    return "EnvioRps";

                case Servico.NFSeEmissaoNota:
                    return "EmissaoNota";

                case Servico.NFSeTesteEnvioLoteRps:
                    return "TesteEnvioLoteRps";

                default:
                    throw new System.InvalidOperationException(
                        $"O serviço {Configuracoes.Servico} não pode ser executado pela classe {nameof(GerarNfse)}. " +
                        $"Serviços aceitos: {Servico.NFSeGerarNfse}, {Servico.NFSeRecepcionarLoteRps}, " +
                        $"{Servico.NFSeRecepcionarLoteRpsSincrono}, {Servico.NFSeGerarNfseIndicativoDecisaoJudicial}, " +
                        $"{Servico.NFSeEnviarLoteNotas}, {Servico.NFSeEnvioLoteRps}, {Servico.NFSeEnvioRps}, " +
                        $"{Servico.NFSeEmissaoNota} e {Servico.NFSeTesteEnvioLoteRps}.");
            }
        }

        /// <summary>
        /// Definir o valor de algumas das propriedades do objeto "Configuracoes"
        /// </summary>
        protected override void DefinirConfiguracao()
        {
            if (!Configuracoes.Definida)
            {
                base.DefinirConfiguracao();
            }
        }

        /// <inheritdoc/>
        protected override void XmlValidar()
        {
            if (Configuracoes.PadraoNFSe == PadraoNFSe.NACIONAL)
            {
                ValidarRotaEmissaoNacional();
            }

            base.XmlValidar();
        }

        private void ValidarRotaEmissaoNacional()
        {
            if (GetType() == typeof(GerarNfse) &&
                Configuracoes.Servico != Servico.NFSeGerarNfse &&
                Configuracoes.Servico != Servico.NFSeGerarNfseIndicativoDecisaoJudicial)
            {
                return;
            }

            var nomeOperacao = ObterNomeTagServico();
            var versao = Configuracoes.ObterVersaoEmissaoNacional(nomeOperacao, ConteudoXML);
            if (versao != null && !Configuracoes.RotaNacionalCarregada(nomeOperacao, versao))
            {
                Configuracoes.Definida = false;
                DefinirConfiguracao();
            }

            if (versao == "1.02")
            {
                // Limpa a URL anterior antes de validar a rota do ambiente atual.
                Configuracoes.RequestURI = string.Empty;
                ValidarAmbienteDpsNacional102(nomeOperacao);
                Configuracoes.RequestURI = Configuracoes.ObterUriEmissaoNacional102();
            }
        }

        private void ValidarAmbienteDpsNacional102(string nomeOperacao)
        {
            const string ns = NfseNs.Ns;
            var raiz = ConteudoXML.DocumentElement;
            var judicial = nomeOperacao == NomeOperacaoJudicial;
            var raizEsperada = judicial ? "NFSe" : "DPS";
            if (raiz.LocalName != raizEsperada || raiz.NamespaceURI != ns)
            {
                throw new ValidarXMLException($"O serviço {nomeOperacao} exige um XML 1.02 com raiz {raizEsperada} no namespace {ns}.");
            }

            var dps = judicial ? raiz["infNFSe", ns]?["DPS", ns] : raiz;
            var tpAmb = dps?["infDPS", ns]?["tpAmb", ns]?.InnerText;
            var ambienteConfigurado = (int)Configuracoes.TipoAmbiente;
            if (!int.TryParse(tpAmb, NumberStyles.Integer, CultureInfo.InvariantCulture, out var ambienteDps) ||
                ambienteDps != ambienteConfigurado)
            {
                throw new ValidarXMLException(
                    $"O tpAmb da DPS 1.02 ('{tpAmb ?? "ausente"}') deve corresponder ao ambiente configurado ({ambienteConfigurado}).");
            }
        }

        /// <summary>
        /// Resultado quando GerarNfse foi bem-sucedido (apenas para padrão NACIONAL).
        /// Retorna null se houve erro (usar ResultErro).
        /// </summary>
#if INTEROP
        [ComVisible(true)]
#endif
        public Xml.NFSe.NACIONAL.NFSe.NFSe Result
        {
            get
            {
                if (string.IsNullOrWhiteSpace(RetornoWSString))
                    return null;

                try
                {
                    var tagRaiz = RetornoWSXML.DocumentElement?.Name;
                    if (tagRaiz == "NFSe")
                    {
                        return XMLUtility.Deserializar<Xml.NFSe.NACIONAL.NFSe.NFSe>(RetornoWSXML);
                    }
                    return null;
                }
                catch
                {
                    return null;
                }
            }
        }

#if INTEROP

        /// <summary>
        /// Executa o serviço: Assina o XML, valida e envia para o web-service
        /// </summary>
        /// <param name="conteudoXML">Conteúdo do XML que será enviado para o WebService</param>
        /// <param name="configuracao">Objeto "Configuracoes" com as propriedade necessária para a execução do serviço</param>
        public override void Executar(string conteudoXML, Configuracao configuracao) => base.Executar(conteudoXML, configuracao);

#endif

        /// <summary>
        /// Executar o serviço
        /// </summary>
#if INTEROP
        [ComVisible(false)]
#endif
        public override void Executar()
        {
            if (!Configuracoes.Definida)
            {
                DefinirConfiguracao();
            }

            base.Executar();
        }
    }
}
