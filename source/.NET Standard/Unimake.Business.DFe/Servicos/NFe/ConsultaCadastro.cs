#if INTEROP
using System.Runtime.InteropServices;
#endif
using System;
using System.Net;
using System.Xml;
using Unimake.Business.DFe.Lookup;
using Unimake.Business.DFe.Servicos.Interop;
using Unimake.Business.DFe.Utility;
using Unimake.Business.DFe.Xml.NFe;
using Unimake.Exceptions;

namespace Unimake.Business.DFe.Servicos.NFe
{
    /// <summary>
    /// Enviar o XML de consulta cadastro do contribuinte para o web-service
    /// </summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Servicos.NFe.ConsultaCadastro")]
    [ComVisible(true)]
#endif
    public class ConsultaCadastro : ServicoBase, IInteropService<ConsCadBase>
    {
        private const string NamespaceNFe = "http://www.portalfiscal.inf.br/nfe";
        private InfCons consultaCnpj;

        #region Protected Methods

        /// <inheritdoc/>
#if INTEROP
        [ComVisible(false)]
#endif
        protected override void Inicializar(XmlDocument conteudoXML, Configuracao configuracao)
        {
            consultaCnpj = null;
            LimparRetornoWS();
            if (configuracao != null && PermiteConsultaAlternativa(configuracao.TipoDFe))
            {
                var consulta = XMLUtility.Deserializar<ConsCad>(conteudoXML);
                var uf = (int)(consulta.InfCons?.UF ?? 0);
                if (consulta.Versao == "2.00" && uf >= 11 && uf <= 53 && !string.IsNullOrWhiteSpace(consulta.InfCons.CNPJ))
                {
                    consultaCnpj = consulta.InfCons;
                }
            }

            base.Inicializar(conteudoXML, configuracao);
        }

        private bool PermiteConsultaAlternativa(TipoDFe tipoConfigurado)
        {
            var classe = GetType();
            // Os construtores herdados também aceitam a configuração padrão, que aponta para NF-e.
            var usaNFe = tipoConfigurado == TipoDFe.NFe;
            return (classe == typeof(ConsultaCadastro) && usaNFe) ||
                   (classe == typeof(NFCe.ConsultaCadastro) && (usaNFe || tipoConfigurado == TipoDFe.NFCe)) ||
                   (classe == typeof(CTe.ConsultaCadastro) && (usaNFe || tipoConfigurado == TipoDFe.CTe)) ||
                   (classe == typeof(CTeOS.ConsultaCadastro) && (usaNFe || tipoConfigurado == TipoDFe.CTeOS));
        }

        /// <summary>
        /// Definir o valor de algumas das propriedades do objeto "Configuracoes"
        /// </summary>
        protected override void DefinirConfiguracao()
        {
            var xml = new ConsCad();
            xml = xml.LerXML<ConsCad>(ConteudoXML);

            if (!Configuracoes.Definida)
            {
                Configuracoes.Servico = Servico.NFeConsultaCadastro;
                Configuracoes.CodigoUF = (int)xml.InfCons.UF;
                Configuracoes.Modelo = ModeloDFe.NFe;
                Configuracoes.SchemaVersao = xml.Versao;
                Configuracoes.TipoAmbiente = TipoAmbiente.Producao;
                Configuracoes.TipoEmissao = TipoEmissao.Normal;

                if (consultaCnpj == null)
                {
                    base.DefinirConfiguracao();
                }
                else
                {
                    Configuracoes.Carregar(nameof(ConsultaCadastro), null, permitirConsultaCadastroSemRota: true);
                }
            }
        }

        #endregion Protected Methods

        #region Public Properties

        /// <summary>
        /// Conteúdo retornado pelo web-service depois do envio do XML
        /// </summary>
        public RetConsCad Result
        {
            get
            {
                if (!string.IsNullOrWhiteSpace(RetornoWSString))
                {
                    return XMLUtility.Deserializar<RetConsCad>(RetornoWSXML);
                }

                return new RetConsCad
                {
                    InfCons = new InfConsRetorno
                    {
                        CStat = 0,
                        XMotivo = "Ocorreu uma falha ao tentar criar o objeto a partir do XML retornado da SEFAZ."
                    }
                };
            }
        }

        #endregion Public Properties

        #region Public Constructors

        /// <summary>
        /// Construtor
        /// </summary>
        /// <param name="consCad">Objeto contendo o XML a ser enviado</param>
        /// <param name="configuracao">Configurações para conexão e envio do XML para o web-service</param>
        public ConsultaCadastro(ConsCadBase consCad, Configuracao configuracao) : this()
        {
            if (configuracao is null)
            {
                throw new ArgumentNullException(nameof(configuracao));
            }

            Inicializar(consCad?.GerarXML() ?? throw new ArgumentNullException(nameof(consCad)), configuracao);
        }

        /// <summary>
        /// Construtor
        /// </summary>
        /// <param name="conteudoXML">String do XML a ser enviado</param>
        /// <param name="configuracao">Configurações para conexão e envio do XML para o web-service</param>
        public ConsultaCadastro(string conteudoXML, Configuracao configuracao) : this()
        {
            if (configuracao is null)
            {
                throw new ArgumentNullException(nameof(configuracao));
            }

            var doc = new XmlDocument();
            doc.LoadXml(conteudoXML);

            Inicializar(doc, configuracao);
        }

        /// <summary>
        /// Construtor
        /// </summary>
        public ConsultaCadastro() : base() { }

        ///<summary>
        ///Construtor simplificado para uso de API
        /// </summary>
        /// <param name="ufBrasil">UF do contribuinte</param>
        /// <param name="cnpj">CNPJ do contribuinte</param>
        /// <param name="configuracao">Config para conexão e envio do XML</param>
        public ConsultaCadastro(UFBrasil ufBrasil, string cnpj, Configuracao configuracao) : this()
        {
            if (!Enum.IsDefined(typeof(UFBrasil), ufBrasil))
            {
                throw new ArgumentNullException(nameof(ufBrasil));
            }

            if (cnpj.IsNullOrEmpty())
            {
                throw new ArgumentNullException(nameof(cnpj));
            }

            if (configuracao is null)
            {
                throw new ArgumentNullException(nameof(configuracao));
            }

            var xml = new ConsCad
            {
                Versao = "2.00",
                InfCons = new InfCons
                {
                    CNPJ = cnpj,
                    UF = ufBrasil
                }
            };

            var doc = new XmlDocument();
            doc.LoadXml(xml?.GerarXML().OuterXml);

            Inicializar(doc, configuracao);
        }

        #endregion Public Constructors

        #region Public Methods

        /// <summary>
        /// Executa o serviço: Assina o XML, valida e envia para o web-service
        /// </summary>
#if INTEROP
        [ComVisible(false)]
#endif
        public override void Executar()
        {
            LimparRetornoWS();
            if (consultaCnpj != null && !Configuracoes.IsAPI && string.IsNullOrWhiteSpace(
                Configuracoes.TipoAmbiente == TipoAmbiente.Homologacao ? Configuracoes.WebEnderecoHomologacao : Configuracoes.WebEnderecoProducao))
            {
                ExecutarConsultaAlternativa(null);
                return;
            }

            try
            {
                base.Executar();
                AjustarRetornoSefaz();
            }
            catch (Exception ex) when (consultaCnpj != null)
            {
                if (!EhFalhaTecnica(ex))
                {
                    throw;
                }
                ExecutarConsultaAlternativa(ex);
                return;
            }

            if (consultaCnpj != null && DeveConsultarAlternativa())
            {
                ExecutarConsultaAlternativa(null);
            }
        }

        private bool EhFalhaTecnica(Exception ex)
        {
            if (ex is CertificadoDigitalException || ex is ValidarXMLException)
            {
                return false;
            }

            return (int)UltimoHttpSoap >= 500 ||
                   (UltimoHttpSoap == HttpStatusCode.OK && (ex is ValidarXMLRetornoException || ex is XmlException)) ||
                   (ex is WebException web && (web.Status == WebExceptionStatus.Timeout ||
                                               web.Status == WebExceptionStatus.ConnectFailure ||
                                               web.Status == WebExceptionStatus.ReceiveFailure));
        }

        private bool DeveConsultarAlternativa()
        {
            var raiz = RetornoWSXML?.DocumentElement;
            var status = raiz?.SelectSingleNode("./*[local-name()='infCons' and namespace-uri()='" + NamespaceNFe +
                                               "']/*[local-name()='cStat' and namespace-uri()='" + NamespaceNFe + "']");
            if (raiz?.LocalName == "retConsCad" && raiz.NamespaceURI == NamespaceNFe &&
                int.TryParse(status?.InnerText, out var codigo) && codigo > 0)
            {
                return ClassificadorDisponibilidade.EhIndisponibilidadeFiscal(codigo);
            }

            return (int)HttpStatusCode >= 500 || HttpStatusCode == HttpStatusCode.OK;
        }

        private void ExecutarConsultaAlternativa(Exception falhaSefaz)
        {
            RetConsCad retorno;
            var status = HttpStatusCode.OK;
            try
            {
                retorno = ConsultaCadastroCnpjWs.Consultar(consultaCnpj, Configuracoes);
            }
            catch (PessoaLookupException)
            {
                retorno = ConsultaCadastroCnpjWs.SemDados(consultaCnpj);
                status = 0;
            }

            var xml = retorno.GerarXML();
            SessaoObservacaoDisponibilidade.ConcluirTentativaFiscalAntesDaConsultaAlternativa(
                Configuracoes, RetornoWSXML, HttpStatusCode != 0 ? HttpStatusCode : UltimoHttpSoap, falhaSefaz);
            RetornoWSXML = xml;
            RetornoWSString = xml.OuterXml;
            RetornoWSRawString = null;
            HttpStatusCode = status;
        }

        private void AjustarRetornoSefaz()
        {
            if (RetornoWSXML == null)
            {
                return;
            }

            //Mato Grosso do Sul está retornando o XML da consulta cadastro fora do padrão, vou ter que intervir neste ponto para fazer a correção
            if (Configuracoes.CodigoUF == (int)UFBrasil.MT)
            {
                if (RetornoWSXML.GetElementsByTagName("retConsCad")[0] != null)
                {
                    RetornoWSString = RetornoWSXML.GetElementsByTagName("retConsCad")[0].OuterXml;
                    RetornoWSXML.LoadXml(RetornoWSString);
                }
            }
            else if (Configuracoes.CodigoUF == (int)UFBrasil.MG)
            {
                if (RetornoWSXML.GetElementsByTagName("retConsCad")[0] != null)
                {
                    RetornoWSString = RetornoWSString.Replace("<retConsCad xmlns:ns2=\"http://www.portalfiscal.inf.br/nfe\" versao=\"2.00\" xmlns=\"http://www.portalfiscal.inf.br/nfe/wsdl/CadConsultaCadastro4\">", "<retConsCad versao=\"2.00\" xmlns=\"http://www.portalfiscal.inf.br/nfe\">");
                    RetornoWSXML.LoadXml(RetornoWSString);
                }
            }
        }

#if INTEROP

        /// <summary>
        /// Executa o serviço: Assina o XML, valida e envia para o web-service
        /// </summary>
        /// <param name="consCad">Objeto contendo o XML a ser enviado</param>
        /// <param name="configuracao">Configurações a serem utilizadas na conexão e envio do XML para o web-service</param>
        [ComVisible(true)]
        public void Executar(ConsCadBase consCad, Configuracao configuracao)
        {
            try
            {
                if (configuracao is null)
                {
                    throw new ArgumentNullException(nameof(configuracao));
                }

                Inicializar(consCad?.GerarXML() ?? throw new ArgumentNullException(nameof(consCad)), configuracao);
                Executar();
            }
            catch (ValidarXMLException ex)
            {
                ThrowHelper.Instance.Throw(ex);
            }
            catch (CertificadoDigitalException ex)
            {
                ThrowHelper.Instance.Throw(ex);
            }
            catch (Exception ex)
            {
                ThrowHelper.Instance.Throw(ex);
            }
        }

#endif

        /// <summary>
        /// Grava o XML de Distribuição em uma pasta definida - (Para este serviço não tem XML de distribuição).
        /// </summary>
        /// <param name="pasta">Pasta onde é para ser gravado do XML</param>
        /// <param name="nomeArquivo">Nome para o arquivo XML</param>
        /// <param name="conteudoXML">Conteúdo do XML</param>
        public override void GravarXmlDistribuicao(string pasta, string nomeArquivo, string conteudoXML)
        {
            try
            {
                throw new Exception("Não existe XML de distribuição para consulta cadastro do contribuinte.");
            }
            catch (Exception ex)
            {
                ThrowHelper.Instance.Throw(ex);
            }
        }

        #endregion Public Methods
    }
}
