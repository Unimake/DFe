#if INTEROP
using System.Runtime.InteropServices;
#endif
using System;
using System.Collections.Generic;
using System.IO;
using System.Net.Http;
using System.Reflection;
using System.Security.Cryptography.X509Certificates;
using System.Xml;
using Unimake.Business.DFe.Security;
using Unimake.Business.DFe.Utility;
using Unimake.Business.Security;
using Unimake.Exceptions;

namespace Unimake.Business.DFe.Servicos
{
    /// <summary>
    /// Classe das configurações para conexão e envio dos XMLs para os webservices
    /// </summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Servicos.Configuracao")]
    [ComVisible(true)]
#endif
    public class Configuracao
    {
        #region Private Fields

        private X509Certificate2 _certificadoDigital;
        private readonly Assembly _assembly = Assembly.GetExecutingAssembly();

        #endregion Private Fields

        #region Internal Properties

        internal X509Certificate2 CertificadoDigitalCarregado => _certificadoDigital;

        #endregion Internal Properties

        #region Private Properties

        /// <summary>
        /// Namespace onde estão contidos os XMLs de configurações embutidos na DLL por tipo de documento (NFe, NFCe, CTe, etc...)
        /// </summary>
        private string NamespaceConfig => Configuration.NamespaceConfig + TipoDFe.ToString() + ".";

        /// <summary>
        /// Nome da tag que contem as propriedades de acordo com o serviço que está sendo executado
        /// </summary>
        private string NomeTagServico { get; set; }

        internal void DefinirNomeTagServico(string nome) => NomeTagServico = nome;

        // Identidade da operação carregada; alguns enums agrupam serviços com retornos distintos.
        // Leitura exclusiva do diagnóstico, sem alterar configuração, transporte ou contrato COM.
        internal string NomeServicoObservacaoDisponibilidade => NomeTagServico;

        // A identidade da fotografia não altera Servico, usado historicamente pelo transporte/configuração.
        internal Servico ServicoObservacaoDisponibilidade => NomeTagServico == "RecepcaoEvento"
            ? TipoDFe == TipoDFe.CTe || TipoDFe == TipoDFe.CTeOS ? Servico.CTeRecepcaoEvento
                : TipoDFe == TipoDFe.MDFe ? Servico.MDFeRecepcaoEvento : Servico
            : Servico;


        #endregion 

        #region Private Methods

        /// <summary>
        /// Carregar certificado digital direto do arquivo .PFX
        /// </summary>
        /// <returns>Objeto do certificado digital</returns>
        private X509Certificate2 GetX509Certificate()
        {
            //Se já tem certificado digital informado
            if (_certificadoDigital != null)
            {
                return _certificadoDigital;
            }

            #region Tenta carregar certificado A1 apontando direto o caminho do .PFX

            if (!string.IsNullOrWhiteSpace(CertificadoArquivo) && !string.IsNullOrWhiteSpace(CertificadoSenha))
            {
                _certificadoDigital = new CertificadoDigital().CarregarCertificadoDigitalA1(
                    CertificadoArquivo,
                    CertificadoSenha,
                    CertificadoKeyStorageFlags);
            }

            #endregion

            #region Tenta carregar o certificado A1 de um base64

            else if (!string.IsNullOrWhiteSpace(CertificadoBase64) && !string.IsNullOrWhiteSpace(CertificadoSenha))
            {
                var buffer = Convert.FromBase64String(CertificadoBase64);

                _certificadoDigital = new X509Certificate2(
                    buffer,
                    CertificadoSenha,
                    CertificadoKeyStorageFlags);
            }

            #endregion

            #region Tenta encontrar o certificado digital no repositório do windows via SerialNumber ou Thumbprint

            else if (!string.IsNullOrWhiteSpace(CertificadoSerialNumberOrThumbPrint))
            {
                var store = new X509Store("MY", StoreLocation.CurrentUser);
                store.Open(OpenFlags.ReadOnly | OpenFlags.OpenExistingOnly);
                var collection = store.Certificates;
                var collection1 = collection.Find(X509FindType.FindByTimeValid, DateTime.Now, false);
                var collection2 = collection1.Find(X509FindType.FindByKeyUsage, X509KeyUsageFlags.DigitalSignature, false);

                //Primeiro tento encontrar pelo thumbprint
                var collection3 = collection2.Find(X509FindType.FindByThumbprint, CertificadoSerialNumberOrThumbPrint, false);
                if (collection3.Count > 0)
                {
                    _certificadoDigital = collection3[0];
                }
                else
                {
                    //Se não encontrou pelo thumbprint tento pelo SerialNumber pegando o mesmo thumbprint que veio no arquivo de configurações para ver se não encontro.
                    collection3 = collection2.Find(X509FindType.FindBySerialNumber, CertificadoSerialNumberOrThumbPrint, false);

                    if (collection3.Count > 0)
                    {
                        _certificadoDigital = collection3[0];
                    }
                }
            }

            if (_certificadoDigital != null)
            {
                if (DateTime.Now > _certificadoDigital.NotAfter)
                {
                    throw new CertificadoDigitalException("Certificado digital está vencido. Data expiração: " + _certificadoDigital.NotAfter.ToString("G"), ErrorCodes.CertificadoVencido);
                }
            }

            #endregion

            return _certificadoDigital;
        }

        /// <summary>
        /// Retorna o nome do arquivo de configurações específicas do estado, município, etc...
        /// </summary>
        /// <param name="arqConfig">Arquivo de configuração</param>
        /// <returns>Retorna Namespace + Nome do arquivo de configuração de serviços</returns>
        private string GetConfigFile(string arqConfig) => NamespaceConfig + arqConfig;

        /// <summary>
        /// Ler conteúdo do arquivo de configurações contido nos recursos da DLL
        /// </summary>
        /// <param name="arquivo">Nome do arquivo que é para ler o conteúdo</param>
        /// <returns>Stream do arquivo de configuração contido nos recursos da DLL</returns>
        public Stream LoadXmlConfig(string arquivo) => _assembly.GetManifestResourceStream(arquivo);

        /// <summary>
        /// Ler as configurações do XML
        /// </summary>
        /// <param name="doc">Documento XML</param>
        /// <param name="arqConfig">Nome do arquivo de configuração</param>
        /// <param name="lerConfigPadrao">Efetua a leitura do XML que contem as configurações padrões?</param>
        /// <param name="permitirConsultaCadastroSemRota">Permite inicializar a Consulta Cadastro para usar a fonte alternativa quando faltar a rota.</param>
        private void LerConfig(XmlDocument doc, string arqConfig, bool lerConfigPadrao, bool permitirConsultaCadastroSemRota = false)
        {
            if (lerConfigPadrao && doc.GetElementsByTagName("Servicos")[0] != null)
            {
                LerConfigPadrao();
            }

            var achouConfigVersao = false;

            var listServicos = doc.GetElementsByTagName("Servicos");
            foreach (var nodeServicos in listServicos)
            {
                var elementServicos = (XmlElement)nodeServicos;

                if (elementServicos.GetAttribute("ID") == TipoDFe.ToString())
                {
                    var listPropriedades = elementServicos.GetElementsByTagName(NomeTagServico);

                    foreach (var nodePropridades in listPropriedades)
                    {
                        var elementPropriedades = (XmlElement)nodePropridades;
                        if (elementPropriedades.GetAttribute("versao") == SchemaVersao)
                        {
                            achouConfigVersao = true;

                            if (XMLUtility.TagExist(elementPropriedades, "Descricao"))
                            {
                                Descricao = XMLUtility.TagRead(elementPropriedades, "Descricao");
                            }

                            if (XMLUtility.TagExist(elementPropriedades, "WebActionHomologacao"))
                            {
                                WebActionHomologacao = XMLUtility.TagRead(elementPropriedades, "WebActionHomologacao");
                            }

                            if (XMLUtility.TagExist(elementPropriedades, "WebActionProducao"))
                            {
                                WebActionProducao = XMLUtility.TagRead(elementPropriedades, "WebActionProducao");
                            }

                            if (XMLUtility.TagExist(elementPropriedades, "WebEnderecoHomologacao"))
                            {
                                WebEnderecoHomologacao = XMLUtility.TagRead(elementPropriedades, "WebEnderecoHomologacao");
                            }

                            if (XMLUtility.TagExist(elementPropriedades, "WebEnderecoProducao"))
                            {
                                WebEnderecoProducao = XMLUtility.TagRead(elementPropriedades, "WebEnderecoProducao");
                            }

                            if (XMLUtility.TagExist(elementPropriedades, "WebContentType"))
                            {
                                WebContentType = XMLUtility.TagRead(elementPropriedades, "WebContentType");
                            }

                            if (XMLUtility.TagExist(elementPropriedades, "WebSoapString"))
                            {
                                WebSoapString = XMLUtility.TagRead(elementPropriedades, "WebSoapString");
                            }

                            if (XMLUtility.TagExist(elementPropriedades, "WebSoapStringProducao"))
                            {
                                WebSoapStringProducao = XMLUtility.TagRead(elementPropriedades, "WebSoapStringProducao");
                            }

                            if (XMLUtility.TagExist(elementPropriedades, "WebSoapStringHomologacao"))
                            {
                                WebSoapStringHomologacao = XMLUtility.TagRead(elementPropriedades, "WebSoapStringHomologacao");
                            }

                            if (XMLUtility.TagExist(elementPropriedades, "GZIPCompress"))
                            {
                                GZIPCompress = (XMLUtility.TagRead(elementPropriedades, "GZIPCompress").ToLower() == "true" ? true : false);
                            }

                            if (XMLUtility.TagExist(elementPropriedades, "WebSoapVersion"))
                            {
                                WebSoapVersion = XMLUtility.TagRead(elementPropriedades, "WebSoapVersion");
                            }

                            if (XMLUtility.TagExist(elementPropriedades, "WebTagRetorno"))
                            {
                                WebTagRetorno = XMLUtility.TagRead(elementPropriedades, "WebTagRetorno");
                            }

                            if (XMLUtility.TagExist(elementPropriedades, "WebTagRetornoHomologacao"))
                            {
                                WebTagRetornoHomologacao = XMLUtility.TagRead(elementPropriedades, "WebTagRetornoHomologacao");
                            }

                            if (XMLUtility.TagExist(elementPropriedades, "WebEncodingRetorno"))
                            {
                                WebEncodingRetorno = XMLUtility.TagRead(elementPropriedades, "WebEncodingRetorno");
                            }

                            if (XMLUtility.TagExist(elementPropriedades, "TargetNS"))
                            {
                                TargetNS = XMLUtility.TagRead(elementPropriedades, "TargetNS");
                            }

                            if (XMLUtility.TagExist(elementPropriedades, "SchemaVersao"))
                            {
                                SchemaVersao = XMLUtility.TagRead(elementPropriedades, "SchemaVersao");
                            }

                            if (XMLUtility.TagExist(elementPropriedades, "TagExtraAssinatura"))
                            {
                                TagExtraAssinatura = XMLUtility.TagRead(elementPropriedades, "TagExtraAssinatura");
                            }

                            if (XMLUtility.TagExist(elementPropriedades, "TagExtraAtributoID"))
                            {
                                TagExtraAtributoID = XMLUtility.TagRead(elementPropriedades, "TagExtraAtributoID");
                            }

                            if (XMLUtility.TagExist(elementPropriedades, "UrlQrCodeHomologacao"))
                            {
                                UrlQrCodeHomologacao = XMLUtility.TagRead(elementPropriedades, "UrlQrCodeHomologacao");
                            }

                            if (XMLUtility.TagExist(elementPropriedades, "UrlQrCodeProducao"))
                            {
                                UrlQrCodeProducao = XMLUtility.TagRead(elementPropriedades, "UrlQrCodeProducao");
                            }

                            if (XMLUtility.TagExist(elementPropriedades, "UrlChaveHomologacao"))
                            {
                                UrlChaveHomologacao = XMLUtility.TagRead(elementPropriedades, "UrlChaveHomologacao");
                            }

                            if (XMLUtility.TagExist(elementPropriedades, "UrlChaveProducao"))
                            {
                                UrlChaveProducao = XMLUtility.TagRead(elementPropriedades, "UrlChaveProducao");
                            }

                            if (XMLUtility.TagExist(elementPropriedades, "RequestURIProducao"))
                            {
                                RequestURIProducao = XMLUtility.TagRead(elementPropriedades, "RequestURIProducao");
                            }

                            if (XMLUtility.TagExist(elementPropriedades, "RequestURIHomologacao"))
                            {
                                RequestURIHomologacao = XMLUtility.TagRead(elementPropriedades, "RequestURIHomologacao");
                            }

                            if (XMLUtility.TagExist(elementPropriedades, "RequestURILoginProducao"))
                            {
                                RequestURILoginProducao = XMLUtility.TagRead(elementPropriedades, "RequestURILoginProducao");
                            }

                            if (XMLUtility.TagExist(elementPropriedades, "RequestURILoginHomologacao"))
                            {
                                RequestURILoginHomologacao = XMLUtility.TagRead(elementPropriedades, "RequestURILoginHomologacao");
                            }

                            if (XMLUtility.TagExist(elementPropriedades, "MetodoAPI"))
                            {
                                MetodoAPI = XMLUtility.TagRead(elementPropriedades, "MetodoAPI");
                            }

                            if (XMLUtility.TagExist(elementPropriedades, "LoginConexao"))
                            {
                                LoginConexao = XMLUtility.TagRead(elementPropriedades, "LoginConexao").ToLower() == "true" ? true : false;
                            }
                            if (XMLUtility.TagExist(elementPropriedades, "ResponseMediaType"))
                            {
                                ResponseMediaType = XMLUtility.TagRead(elementPropriedades, "ResponseMediaType");
                            }

                            if (XMLUtility.TagExist(elementPropriedades, "CodigoTom"))
                            {
                                CodigoTom = XMLUtility.TagRead(elementPropriedades, "CodigoTom");
                            }

                            if (XMLUtility.TagExist(elementPropriedades, "AssinaCanonicalizacaoExclusiva"))
                            {
                                AssinaCanonicalizacaoExclusiva = XMLUtility.TagRead(elementPropriedades, "AssinaCanonicalizacaoExclusiva").ToLower() == "true";
                            }

                            if (XMLUtility.TagExist(elementPropriedades, "UsaCertificadoDigital"))
                            {
                                UsaCertificadoDigital = XMLUtility.TagRead(elementPropriedades, "UsaCertificadoDigital").ToLower() == "true" ? true : false;
                            }

                            if (XMLUtility.TagExist(elementPropriedades, "ConverteSenhaBase64"))
                            {
                                ConverteSenhaBase64 = XMLUtility.TagRead(elementPropriedades, "ConverteSenhaBase64").ToLower() == "true" ? true : false;
                            }

                            if (XMLUtility.TagExist(elementPropriedades, "NaoAssina"))
                            {
                                var naoAssina = XMLUtility.TagRead(elementPropriedades, "NaoAssina").ToLower();
                                if (!string.IsNullOrWhiteSpace(naoAssina))
                                {
                                    NaoAssina = naoAssina == "homologação" ? TipoAmbiente.Homologacao : TipoAmbiente.Producao;
                                }
                            }

                            if (XMLUtility.TagExist(elementPropriedades, "SignatureAlgorithmType"))
                            {
                                SignatureAlgorithmType = XMLUtility.TagRead(elementPropriedades, "SignatureAlgorithmType").ToLower() == "sha256" ? AlgorithmType.Sha256 : AlgorithmType.Sha1;
                            }

                            if (XMLUtility.TagExist(elementPropriedades, "EncriptaTagAssinatura"))
                            {
                                EncriptaTagAssinatura = XMLUtility.TagRead(elementPropriedades, "EncriptaTagAssinatura").ToLower() == "true" ? true : false;
                            }

                            if (XMLUtility.TagExist(elementPropriedades, "EncriptaTagAssinatura"))
                            {
                                EncriptaTagAssinatura = XMLUtility.TagRead(elementPropriedades, "EncriptaTagAssinatura").ToLower() == "true" ? true : false;
                            }

                            if (XMLUtility.TagExist(elementPropriedades, "TemCDATA"))
                            {
                                TemCDATA = XMLUtility.TagRead(elementPropriedades, "TemCDATA").ToLower() == "true" ? true : false;
                            }

                            if (XMLUtility.TagExist(elementPropriedades, "TimeOutWebServiceConnect"))
                            {
                                var timeOut = Convert.ToInt32(XMLUtility.TagRead(elementPropriedades, "TimeOutWebServiceConnect"));
                                if (timeOut > 0)
                                {
                                    TimeOutWebServiceConnect = timeOut;
                                }
                            }

                            //Verificar se existem URLs para consulta de recibos de eventos
                            if (XMLUtility.TagExist(elementPropriedades, "UrlsRecibosEventos"))
                            {
                                var listUrlsRecibosEventos = elementPropriedades.GetElementsByTagName("UrlsRecibosEventos");

                                foreach (var nodeUrlsRecibosEventos in listUrlsRecibosEventos)
                                {
                                    var elementUrlsRecibosEventos = (XmlElement)nodeUrlsRecibosEventos;

                                    var listUrl = elementUrlsRecibosEventos.GetElementsByTagName("Evento");

                                    foreach (var nodeUrl in listUrl)
                                    {
                                        var elementUrl = (XmlElement)nodeUrl;

                                        // Tipo do evento (obrigatório)
                                        var tipoNodes = elementUrl.GetElementsByTagName("Tipo");
                                        if (tipoNodes.Count == 0) { continue; }
                                        var eventoRecibo = tipoNodes[0]?.InnerText?.Trim();
                                        if (string.IsNullOrWhiteSpace(eventoRecibo)) { continue; }

                                        // URL primária (obrigatória)
                                        var primariaNodes = elementUrl.GetElementsByTagName("UrlReciboPrimaria");
                                        if (primariaNodes.Count == 0) { continue; }
                                        var urlPrimaria = primariaNodes[0]?.InnerText?.Trim();
                                        if (string.IsNullOrWhiteSpace(urlPrimaria)) { continue; }

                                        // URL secundária (opcional: existe para 4010/4020)
                                        string urlSecundaria = null;
                                        var secundNodes = elementUrl.GetElementsByTagName("UrlReciboSecundaria");
                                        if (secundNodes.Count > 0)
                                        {
                                            urlSecundaria = secundNodes[0]?.InnerText?.Trim();
                                            if (string.IsNullOrWhiteSpace(urlSecundaria))
                                            {
                                                urlSecundaria = null;
                                            }
                                        }

                                        UrlsRecibosEventos[eventoRecibo] = new UrlsRecibosEventos
                                        {
                                            Tipo = eventoRecibo,
                                            UrlReciboPrimaria = urlPrimaria,
                                            UrlReciboSecundaria = urlSecundaria
                                        };
                                    }
                                }
                            }
                        }
                    }

                    break;
                }
            }

            if (!achouConfigVersao)
            {
                if (permitirConsultaCadastroSemRota && doc.GetElementsByTagName(NomeTagServico).Count == 0)
                {
                    return;
                }

                throw new Exception("Não foi localizado as configurações para a versão de schema " + SchemaVersao + " no arquivo de configuração do serviço de " + TipoDFe.ToString() + ".\r\n\r\n" + arqConfig);
            }
            else
            {
                if (Servico == Servico.NFeConsultaCadastro)
                {
                    // O mesmo endpoint atende o RS e as UFs que delegam a Consulta Cadastro à SVRS.
                    if (permitirConsultaCadastroSemRota && arqConfig.EndsWith(".SVRS.xml", StringComparison.OrdinalIgnoreCase) &&
                        CodigoUF != (int)UFBrasil.AC && CodigoUF != (int)UFBrasil.ES && CodigoUF != (int)UFBrasil.PB &&
                        CodigoUF != (int)UFBrasil.RN && CodigoUF != (int)UFBrasil.RS && CodigoUF != (int)UFBrasil.SC)
                    {
                        WebEnderecoProducao = WebEnderecoHomologacao = null;
                    }

                    // Preserva o comportamento das consultas que não usam a fonte alternativa.
                    if (!permitirConsultaCadastroSemRota && (CodigoUF.Equals(14) || CodigoUF.Equals(16) ||
                        CodigoUF.Equals(33) || CodigoUF.Equals(11) ||
                        CodigoUF.Equals(15) || CodigoUF.Equals(22) ||
                        CodigoUF.Equals(27) || CodigoUF.Equals(18) ||
                        CodigoUF.Equals(17)))
                    {
                        throw new Exception(Nome + " não disponibiliza o serviço de " + Servico.GetAttributeDescription() + " para o ambiente de " + (TipoAmbiente == TipoAmbiente.Homologacao ? "homologação." : "produção."));
                    }
                }
                else if (EhEmissaoNacional(NomeTagServico) && SchemaVersao == "1.02")
                {
                    ObterUriEmissaoNacional102();
                }
                else if (TipoAmbiente == TipoAmbiente.Homologacao && (string.IsNullOrWhiteSpace(WebEnderecoHomologacao) && string.IsNullOrWhiteSpace(RequestURIHomologacao)))
                {
                    throw new Exception(Nome + " não disponibiliza o serviço de " + Servico.GetAttributeDescription() + " para o ambiente de homologação.");
                }
                else if (TipoAmbiente == TipoAmbiente.Producao && (string.IsNullOrWhiteSpace(WebEnderecoProducao) && string.IsNullOrWhiteSpace(RequestURIProducao)))
                {
                    throw new Exception(Nome + " não disponibiliza o serviço de " + Servico.GetAttributeDescription() + " para o ambiente de produção.");
                }
            }
        }

        /// <summary>
        /// Ler configurações específicas para sobrepor algumas no caso de estar emitindo em contingência. Exemplo: Carrega a contingência SVCRS e tenho que sobrepor as URLs de QRCode com as do estado, para os que tem.
        /// </summary>
        /// <param name="doc">Documento XML</param>
        private void LerConfigEspecifica(XmlDocument doc)
        {
            var listServicos = doc.GetElementsByTagName("Servicos");
            foreach (var nodeServicos in listServicos)
            {
                var elementServicos = (XmlElement)nodeServicos;

                if (elementServicos.GetAttribute("ID") == TipoDFe.ToString())
                {
                    var listPropriedades = elementServicos.GetElementsByTagName(NomeTagServico);

                    foreach (var nodePropridades in listPropriedades)
                    {
                        var elementPropriedades = (XmlElement)nodePropridades;
                        if (elementPropriedades.GetAttribute("versao") == SchemaVersao)
                        {
                            if (XMLUtility.TagExist(elementPropriedades, "UrlQrCodeHomologacao"))
                            {
                                UrlQrCodeHomologacao = XMLUtility.TagRead(elementPropriedades, "UrlQrCodeHomologacao");
                            }

                            if (XMLUtility.TagExist(elementPropriedades, "UrlQrCodeProducao"))
                            {
                                UrlQrCodeProducao = XMLUtility.TagRead(elementPropriedades, "UrlQrCodeProducao");
                            }

                            if (XMLUtility.TagExist(elementPropriedades, "UrlChaveHomologacao"))
                            {
                                UrlChaveHomologacao = XMLUtility.TagRead(elementPropriedades, "UrlChaveHomologacao");
                            }

                            if (XMLUtility.TagExist(elementPropriedades, "UrlChaveProducao"))
                            {
                                UrlChaveProducao = XMLUtility.TagRead(elementPropriedades, "UrlChaveProducao");
                            }
                        }
                    }

                    break;
                }
            }
        }

        /// <summary>
        /// Busca o arquivo de configuração específica da SEFAZ, Receita Federal ou Prefeitura. Analisa se é para pegar o arquivo de configuração embutido na DLL ou um que esteja em uma pasta.
        /// </summary>
        /// <param name="xmlConfigEspecifico">Nome do XML de configuração específica embutido na DLL</param>
        /// <returns>XML de configuração</returns>
        private XmlDocument BuscarArquivoConfiguracao(string xmlConfigEspecifico)
        {
            var doc = new XmlDocument();

            switch (BuscarConfiguracaoPastaBase)
            {
                case true:
                    var arqConfig = Path.Combine(PastaArquivoConfiguracao, xmlConfigEspecifico.Substring(NamespaceConfig.Length));

                    if (File.Exists(arqConfig))
                    {
                        doc.Load(arqConfig);

                        if (doc.GetElementsByTagName("VersaoConfiguracao").Count > 0)
                        {
                            VersaoConfiguracao = doc.GetElementsByTagName("VersaoConfiguracao")[0].InnerText;
                        }

                        //Versão da DLL é maior que a versão do arquivo de configuração, então o que tem na DLL é mais atual do que o arquivo que está gravado na pasta, vou ignorar.
                        if (Convert.ToDecimal(Info.VersaoDLL) >= Convert.ToDecimal(VersaoConfiguracao))
                        {
                            goto default;
                        }
                    }
                    else
                    {
                        goto default;
                    }

                    break;

                default:
                    doc.Load(LoadXmlConfig(xmlConfigEspecifico));
                    break;
            }

            return doc;
        }

        /// <summary>
        /// Efetua a leitura do XML que contem configurações específicas de cada web-service e atribui o conteúdo nas propriedades do objeto "Configuracoes"
        /// </summary>
        /// <param name="xmlConfigEspecifico">Nome do XML de configuração específica embutido na DLL</param>
        /// <param name="permitirConsultaCadastroSemRota">Permite inicializar a Consulta Cadastro sem rota SEFAZ.</param>
        private void LerXmlConfigEspecifico(string xmlConfigEspecifico, bool permitirConsultaCadastroSemRota = false)
        {
            rotaNacionalCarregada = null;
            ConsultaNacionalPreparada = null;
            var doc = BuscarArquivoConfiguracao(xmlConfigEspecifico);

            #region Leitura do XML do SVC - Sistema Virtual de Contingência

            var svc = false;
            var arqConfigSVC = string.Empty;

            switch (TipoEmissao)
            {
                case TipoEmissao.ContingenciaSVCRS:
                    svc = true;
                    arqConfigSVC = NamespaceConfig + (TipoDFe == TipoDFe.NFe ? "SVCRS.xml" : "SVRS.xml");
                    goto default;

                case TipoEmissao.ContingenciaSVCAN:
                    svc = true;
                    arqConfigSVC = NamespaceConfig + "SVCAN.xml";
                    goto default;

                case TipoEmissao.ContingenciaSVCSP:
                    svc = true;
                    arqConfigSVC = NamespaceConfig + "SVSP.xml";
                    goto default;

                default:
                    if (svc)
                    {
                        doc = BuscarArquivoConfiguracao(arqConfigSVC);
                        LerConfig(doc, arqConfigSVC, true);

                        //Sobrepor algumas configurações do SVC com os do estado, tais como a URL de QRCode. Isso para os estados que tem.
                        doc = BuscarArquivoConfiguracao(xmlConfigEspecifico);
                        LerConfigEspecifica(doc);
                    }
                    break;
            }

            #endregion

            if (!svc)
            {
                #region Leitura do XML herdado, quando tem herança.

                var temHeranca = false;

                if (doc.GetElementsByTagName("Heranca")[0] != null)
                {
                    var arqConfigHeranca = NamespaceConfig + doc.GetElementsByTagName("Heranca")[0].InnerText;

                    temHeranca = true;

                    doc = BuscarArquivoConfiguracao(arqConfigHeranca);
                    LerConfig(doc, arqConfigHeranca, true, permitirConsultaCadastroSemRota);

                    doc = BuscarArquivoConfiguracao(xmlConfigEspecifico);
                }

                #endregion Leitura do XML herdado, quando tem herança.

                try
                {
                    LerConfig(doc, xmlConfigEspecifico, !temHeranca, permitirConsultaCadastroSemRota);
                }
                catch
                {
                    if (!temHeranca) //Se tem herança pode ser que não encontre configuração específica, então não pode retornar a exceção lançada neste ponto.
                    {
                        throw;
                    }
                }
            }

            SubstituirValorPropriedadeVariavel();

            if (EhEmissaoNacional(NomeTagServico) || EhEnvioEventoNacional(NomeTagServico) || EhConsultaNacional(NomeTagServico))
            {
                rotaNacionalCarregada = (NomeTagServico, SchemaVersao, CodigoConfig, TipoAmbiente);
            }
        }

        /// <summary>
        /// Substituir alguns valores de algumas propriedades que possuem variáveis
        /// </summary>
        private void SubstituirValorPropriedadeVariavel()
        {
            AtribuirWebSoapString();

            // 1) Normaliza para evitar NRE nos Replace
            if (WebSoapString == null)
            {
                WebSoapString = string.Empty;
            }

            // Substituições que não dependem de SOAP (URLs base / RequestURI)
            if (!string.IsNullOrWhiteSpace(MunicipioToken) && !string.IsNullOrEmpty(WebEnderecoHomologacao))
                WebEnderecoHomologacao = WebEnderecoHomologacao.Replace("{MunicipioToken}", MunicipioToken);
            else if (!string.IsNullOrWhiteSpace(MunicipioToken) && !string.IsNullOrEmpty(RequestURIHomologacao))
                RequestURIHomologacao = RequestURIHomologacao.Replace("{MunicipioToken}", MunicipioToken);

            if (!string.IsNullOrWhiteSpace(MunicipioToken) && !string.IsNullOrEmpty(WebEnderecoProducao))
                WebEnderecoProducao = WebEnderecoProducao.Replace("{MunicipioToken}", MunicipioToken);
            else if (!string.IsNullOrWhiteSpace(MunicipioToken) && !string.IsNullOrEmpty(RequestURIProducao))
                RequestURIProducao = RequestURIProducao.Replace("{MunicipioToken}", MunicipioToken);

            // 2) Só processa SOAP se houver template
            if (!string.IsNullOrEmpty(WebSoapString))
            {
                if (!string.IsNullOrWhiteSpace(TokenSoap))
                    WebSoapString = WebSoapString.Replace("{TokenSoap}", TokenSoap);

                // Melhor que checar ToString() — evita true sempre
                if (CodigoMunicipio > 0)
                    WebSoapString = WebSoapString.Replace("{CodigoMunicipio}", CodigoMunicipio.ToString());

                if (!string.IsNullOrWhiteSpace(MunicipioUsuario))
                    WebSoapString = WebSoapString.Replace("{MunicipioUsuario}", MunicipioUsuario);

                if (!string.IsNullOrWhiteSpace(MunicipioSenha))
                    WebSoapString = WebSoapString.Replace(
                        "{MunicipioSenha}",
                        ConverteSenhaBase64 ? MunicipioSenha.Base64Encode() : MunicipioSenha
                    );

                var actionWeb = (TipoAmbiente == TipoAmbiente.Homologacao ? WebActionHomologacao : WebActionProducao) ?? string.Empty;
                WebSoapString = WebSoapString.Replace("{ActionWeb}", actionWeb);
                WebSoapString = WebSoapString.Replace("{cUF}", CodigoUF.ToString());
                WebSoapString = WebSoapString.Replace("{versaoDados}", SchemaVersao ?? string.Empty);
            }

            // Ajustes específicos de API (sem SOAP)
            if (Servico == Servico.EFDReinfConsultaLoteAssincrono)
            {
                if (!string.IsNullOrEmpty(RequestURIProducao))
                    RequestURIProducao = RequestURIProducao.Replace("{numeroProtocolo}", NumeroProtocolo ?? string.Empty);
                if (!string.IsNullOrEmpty(RequestURIHomologacao))
                    RequestURIHomologacao = RequestURIHomologacao.Replace("{numeroProtocolo}", NumeroProtocolo ?? string.Empty);
            }

            // Se for a sua ConsultaReciboEvento e você já montou RequestURI depois do base.DefinirConfiguracao(),
            // não há mais nada extra aqui para ela.
        }


        private void AtribuirWebSoapString()
        {
            if (TipoAmbiente == TipoAmbiente.Homologacao)
                WebSoapString = string.IsNullOrWhiteSpace(_webSoapStringHomologacao) ? WebSoapString : _webSoapStringHomologacao;
            else
                WebSoapString = string.IsNullOrWhiteSpace(_webSoapStringProducao) ? WebSoapString : _webSoapStringProducao;
        }

        /// <summary>
        /// Ler as informações do XML de configurações padrões
        /// </summary>
        private void LerConfigPadrao()
        {
            var arqConfig = NamespaceConfig + Configuration.ArquivoConfigPadrao;

            var xmlDoc = new XmlDocument();

            var stream = LoadXmlConfig(arqConfig);
            if (stream != null)
            {
                xmlDoc.Load(stream);
            }
            else
            {
                throw new System.Exception("Não foi localizado o arquivo de configuração padrão do serviço de " + arqConfig);
            }

            var achouConfigVersao = false;
            var listConfigPadrao = xmlDoc.GetElementsByTagName("ConfigPadrao");

            foreach (var nodeConfigPadrao in listConfigPadrao)
            {
                var elementConfigPadrao = (XmlElement)nodeConfigPadrao;

                var listVersao = xmlDoc.GetElementsByTagName("Versao");

                foreach (var nodeVersao in listVersao)
                {
                    var elementVersao = (XmlElement)nodeVersao;

                    if (elementVersao.GetAttribute("ID") == SchemaVersao)
                    {
                        achouConfigVersao = true;
                        if (XMLUtility.TagExist(elementVersao, "WebContentType"))
                        {
                            WebContentType = XMLUtility.TagRead(elementVersao, "WebContentType");
                        }

                        if (XMLUtility.TagExist(elementVersao, "WebSoapString"))
                        {
                            WebSoapString = XMLUtility.TagRead(elementVersao, "WebSoapString");
                        }

                        if (XMLUtility.TagExist(elementVersao, "WebSoapStringProducao"))
                        {
                            WebSoapStringProducao = XMLUtility.TagRead(elementVersao, "WebSoapStringProducao");
                        }

                        if (XMLUtility.TagExist(elementVersao, "WebSoapStringHomologacao"))
                        {
                            WebSoapStringHomologacao = XMLUtility.TagRead(elementVersao, "WebSoapStringHomologacao");
                        }

                        if (XMLUtility.TagExist(elementVersao, "GZIPCompress"))
                        {
                            GZIPCompress = (XMLUtility.TagRead(elementVersao, "GZIPCompress").ToLower() == "true" ? true : false);
                        }

                        if (XMLUtility.TagExist(elementVersao, "WebTagRetorno"))
                        {
                            WebTagRetorno = XMLUtility.TagRead(elementVersao, "WebTagRetorno");
                        }

                        if (XMLUtility.TagExist(elementVersao, "WebEncodingRetorno"))
                        {
                            WebEncodingRetorno = XMLUtility.TagRead(elementVersao, "WebEncodingRetorno");
                        }

                        if (XMLUtility.TagExist(elementVersao, "WebSoapVersion"))
                        {
                            WebSoapVersion = XMLUtility.TagRead(elementVersao, "WebSoapVersion");
                        }

                        if (XMLUtility.TagExist(elementVersao, "SchemaVersao"))
                        {
                            SchemaVersao = XMLUtility.TagRead(elementVersao, "SchemaVersao");
                        }

                        if (XMLUtility.TagExist(elementVersao, "TargetNS"))
                        {
                            TargetNS = XMLUtility.TagRead(elementVersao, "TargetNS");
                        }

                        if (XMLUtility.TagExist(elementVersao, "RequestURIProducao"))
                        {
                            RequestURIProducao = XMLUtility.TagRead(elementVersao, "RequestURIProducao");
                        }

                        if (XMLUtility.TagExist(elementVersao, "RequestURIHomologacao"))
                        {
                            RequestURIHomologacao = XMLUtility.TagRead(elementVersao, "RequestURIHomologacao");
                        }

                        if (XMLUtility.TagExist(elementVersao, "MetodoAPI"))
                        {
                            MetodoAPI = XMLUtility.TagRead(elementVersao, "MetodoAPI");
                        }

                        if (XMLUtility.TagExist(elementVersao, "HostHomologacao"))
                        {
                            HostHomologacao = XMLUtility.TagRead(elementVersao, "HostHomologacao");
                        }

                        if (XMLUtility.TagExist(elementVersao, "HostProducao"))
                        {
                            HostProducao = XMLUtility.TagRead(elementVersao, "HostProducao");
                        }

                        //Vou limpar a versão da configuração, caso alguém informe algo no arquivo padrão, tem que zerar, pois só pode existir valor na configuração específica de cada UF ou Município
                        VersaoConfiguracao = "";

                        break;
                    }
                }
            }

            if (!achouConfigVersao)
            {
                throw new Exception("Não foi localizado as configurações para a versão de schema " + SchemaVersao + " no arquivo de configuração padrão do serviço de " + TipoDFe.ToString() + ".\r\n\r\n" + arqConfig);
            }
        }

        #endregion Private Methods

        #region Public Fields

        /// <summary>
        /// URLs para consulta de recibos do REINF
        /// </summary>
        public Dictionary<string, UrlsRecibosEventos> UrlsRecibosEventos = new Dictionary<string, UrlsRecibosEventos>();

        /// <summary>
        /// HttpContent utilizado para a comunicação
        /// </summary>
        public HttpContent HttpContent { get; set; }

        internal bool UsaWinHttpHandler { get; set; }

        internal bool DesabilitaSelecaoAutomaticaCertificadoCliente { get; set; }

        /// <summary>
        /// 
        /// </summary>
        private string _RequestURI { get; set; }

        /// <summary>
        /// Request URI utilizado na comunicação por API
        /// </summary>
        public string RequestURI
        {
            get
            {
                if (_RequestURI == null)
                {
                    _RequestURI = TipoAmbiente == TipoAmbiente.Homologacao ? RequestURIHomologacao : RequestURIProducao;
                }
                return _RequestURI;
            }
            set
            {
                _RequestURI = value;
            }
        }

        #endregion Public Fields

        #region Public Properties

        /// <summary>
        /// SerialNumber ou ThumbPrint do Certificado Digital
        /// </summary>
        public string CertificadoSerialNumberOrThumbPrint { get; set; }

        /// <summary>
        /// BASE64 do certificado digital A1
        /// </summary>
        public string CertificadoBase64 { get; set; }

        /// <summary>
        /// Caminho completo do certificado digital A1
        /// </summary>
        public string CertificadoArquivo { get; set; }

        /// <summary>
        /// Senha de instalação/uso do certificado digital A1
        /// </summary>
        public string CertificadoSenha { get; set; }

        /// <summary>
        /// Define os sinalizadores de armazenamento utilizados ao importar certificados A1 a partir de arquivo PFX ou Base64,
        /// controlando onde a chave privada será persistida e como ela poderá ser reutilizada durante a comunicação TLS.
        /// O valor padrão preserva o comportamento anterior, deixando o runtime definir o armazenamento da chave.
        /// Pode ser alterado pelo desenvolvedor para atender restrições de ambiente, permissões ou estratégia de segurança.
        /// </summary>
        public X509KeyStorageFlags CertificadoKeyStorageFlags { get; set; } =
            X509KeyStorageFlags.DefaultKeySet;

        /// <summary>
        /// Prepara a conexão TLS com o certificado digital antes do envio SOAP real, sem transmitir o XML fiscal.
        /// Útil para ambientes em que o primeiro handshake TLS do processo falha ao utilizar certificados específicos.
        /// </summary>
        public bool PrepararConexaoTLSAntesDoEnvio { get; set; } = false;

        /// <summary>
        /// Certificado digital
        /// </summary>
        public X509Certificate2 CertificadoDigital
        {
            get => GetX509Certificate();
            set => _certificadoDigital = value;
        }

        /// <summary>
        /// Código da configuração
        /// </summary>
        public int CodigoConfig
        {
            get
            {
                var codigo = (CodigoUF != 0 ? CodigoUF : CodigoMunicipio);
                return codigo;
            }
        }

        /// <summary>
        /// Código da Unidade Federativa (UF)
        /// </summary>
        public int CodigoUF { get; set; }

        /// <summary>
        /// Código do IBGE do Município (Utilizando no envio de NFSe)
        /// </summary>
        public int CodigoMunicipio { get; set; }

        /// <summary>
        /// Padrão da NFSe
        /// </summary>
        public PadraoNFSe PadraoNFSe { get; set; }

        /// <summary>
        /// CSC = Código de segurança do contribuinte. Utilizado para criar o QRCode da NFCe
        /// </summary>
        public string CSC { get; set; }

        /// <summary>
        /// IDToken do CSC (Código de segurança do contribuinte). Utilizado para criar o QRCode da NFCe
        /// </summary>
        public int CSCIDToken { get; set; }

        /// <summary>
        /// Configuração já foi definida anteriormente, não precisa carregar de acordo com os dados do XML
        /// </summary>
        public bool Definida { get; set; }

        /// <summary>
        /// Habilita a coleta passiva e sanitizada de evidências de disponibilidade para esta execução fiscal.
        /// A coleta não cria requisições adicionais e permanece somente em memória.
        /// </summary>
        /// <remarks>Use com CanalObservacoesDisponibilidade e uma sessão por tentativa.
        /// A configuração sozinha não inicia coleta; persistência e agregação pertencem ao consumidor.</remarks>
        public bool ColetarTelemetriaDisponibilidade { get; set; }

        /// <summary>
        /// Descrição do serviço
        /// </summary>
        public string Descricao { get; set; }

        /// <summary>
        /// Tem servidor de proxy?
        /// </summary>
        public bool HasProxy { get; set; } = false;

        /// <summary>
        /// Host - Header API
        /// </summary>
        public string HostHomologacao { get; set; }

        /// <summary>
        /// Host - Header API
        /// </summary>
        public string HostProducao { get; set; }

        /// <summary>
        /// ApiKey - Header API
        /// </summary>
        public string ApiKey { get; set; }

        /// <summary>
        /// Cabeçalhos adicionais que serão enviados para a API.
        /// </summary>
        public IDictionary<string, string> Headers { get; } = new Dictionary<string, string>();

        /// <summary>
        /// AppId para autenticação via Bearer token (uMessenger, eBank, etc.)
        /// </summary>
        public string AppId { get; set; }

        /// <summary>
        /// Secret para autenticação via Bearer token (uMessenger, eBank, etc.)
        /// </summary>
        public string Secret { get; set; }

        /// <summary>
        /// Nome da instância do uMessenger a ser utilizada no envio
        /// </summary>
        public string UMessengerInstanceName { get; set; }

        /// <summary>
        /// Modelo do documento fiscal que é para consultar o status do serviço
        /// </summary>
        public ModeloDFe Modelo { get; set; }

        /// <summary>
        /// Nome do estado ou município
        /// </summary>
        public string Nome { get; set; }

        /// <summary>
        /// Nome da Unidade Federativa (UF)
        /// </summary>
        public string NomeUF { get; set; }

        /// <summary>
        /// True = Detectar o servidor de proxy automaticamente
        /// False = Utiliza os dados de Proxy Default
        /// </summary>
        public bool ProxyAutoDetect { get; set; } = false;

        /// <summary>
        /// Nome, endereço IP ou URI HTTP/HTTPS do servidor de proxy manual
        /// </summary>
        public string ProxyServer { get; set; }

        /// <summary>
        /// Porta do servidor de proxy manual
        /// </summary>
        public int ProxyPort { get; set; }

        /// <summary>
        /// Senha do usuário para conexão do servidor de proxy
        /// </summary>
        public string ProxyPassword { get; set; }

        /// <summary>
        /// Usuário para conexão do servidor de proxy
        /// </summary>
        public string ProxyUser { get; set; }

        /// <summary>
        /// Nome do arquivo de schema para validação do XML
        /// </summary>
        public string SchemaArquivo { get; set; }

        /// <summary>
        /// Versão do schema do XML
        /// </summary>
        public string SchemaVersao { get; set; }

        /// <summary>
        /// Serviço que será executado
        /// </summary>
        public Servico Servico { get; set; }

        /// <summary>
        /// Nome da tag de Assinatura do XML, quando tiver uma terceira tag para assinar (É o caso da Substituição da NFSe)
        /// </summary>
        public string TagExtraAssinatura { get; set; }

        /// <summary>
        /// Nome da tag que tem o atributo de identificador único a ser utilizado no Reference.URI da assinatura
        /// </summary>
        public string TagExtraAtributoID { get; set; }


        /// <summary>
        /// Nome da tag onde você escolhe como deseja que seja tratado o retorno.
        /// </summary>
        public string ResponseMediaType { get; set; }

        /// <summary>
        /// Nome da tag onde é definido o CodigoTOM da cidade
        /// </summary>
        public string CodigoTom { get; set; }

        /// <summary>
        /// Namespace do XML para validação de schema
        /// </summary>
        public string TargetNS { get; set; }

        /// <summary>
        /// Ambiente (2-Homologação ou 1-Produção)
        /// </summary>
        public TipoAmbiente TipoAmbiente { get; set; }

        /// <summary>
        /// Tipo do Documento Fiscal Eletrônico (DF-e)
        /// </summary>
        public TipoDFe TipoDFe { get; set; }

        /// <summary>
        /// Tipo de Emissao (1-Normal, 2-Contingencia, 6/7/8-SVC/AN/RS/SP, ...
        /// </summary>
        public TipoEmissao TipoEmissao { get; set; }

        /// <summary>
        /// URL para consulta do DFe (NFCe e CTe) manualmente no ambiente de homologação
        /// </summary>
        public string UrlChaveHomologacao { get; set; }

        /// <summary>
        /// URL para consulta do DFe (NFCe e CTe) manualmente no ambiente de produção
        /// </summary>
        public string UrlChaveProducao { get; set; }

        /// <summary>
        /// URL para consulta do DFe (NFCe e CTe) via QRCode no ambiente de homologação
        /// </summary>
        public string UrlQrCodeHomologacao { get; set; }

        /// <summary>
        /// URL para consulta do DFe (NFCe e CTe) via QRCode no ambiente de produção
        /// </summary>
        public string UrlQrCodeProducao { get; set; }

        /// <summary>
        /// Ação, do webservice, a ser executada no ambiente de homologação
        /// </summary>
        public string WebActionHomologacao { get; set; }

        /// <summary>
        /// Ação, do webservice, a ser executada no ambiente de produção
        /// </summary>
        public string WebActionProducao { get; set; }

        /// <summary>
        /// ContentType para conexão via classe HttpWebRequest
        /// </summary>
        /// <example>
        /// Exemplos de conteúdo:
        ///
        ///    application/soap+xml; charset=utf-8;
        ///    text/xml; charset=utf-8;
        ///
        /// Deixe o conteúdo em brando para utilizar um valor padrão.
        /// </example>
        public string WebContentType { get; set; }

        /// <summary>
        /// Endereço WebService do ambiente de homologação
        /// </summary>
        public string WebEnderecoHomologacao { get; set; }

        /// <summary>
        /// Endereço WebService do ambiente de produção
        /// </summary>
        public string WebEnderecoProducao { get; set; }

        /// <summary>
        /// Endereco para consumo de API - no ambiente de homologação
        /// </summary>
        public string RequestURIHomologacao { get; set; }

        /// <summary>
        /// Endereco para consumo de API - no ambiente de producao
        /// </summary>
        public string RequestURIProducao { get; set; }

        /// <summary>
        /// Endereço para login na API - produção
        /// </summary>
        public string RequestURILoginProducao { get; set; }

        /// <summary>
        /// Endereço para login na API - homologação
        /// </summary>
        public string RequestURILoginHomologacao { get; set; }

        /// <summary>
        /// Chave de acesso utilizada nos URLs do padrão NACIONAL *(quando se necessita fazer o replace na url)
        /// </summary>
        public string ChaveAcesso { get; set; }

        /// <summary>
        /// Propriedade criada para atender o padrão FIORILLI, Monte Alto - SP; O município não precisa de assinatura em produção mas precisa em homologação.
        /// </summary>
        public TipoAmbiente? NaoAssina;

        /// <summary>
        /// Propriedade criada para atender o padrão DSF Versão 1.0.
        /// </summary>
        public bool EncriptaTagAssinatura { get; set; }

        /// <summary>
        /// Propriedade criada para tratar municípios com mais de um CDATA no SOAP.
        /// </summary>
        public bool TemCDATA { get; set; }

        /// <summary>
        /// O serviço consome API? true ou false
        /// </summary>
        public bool IsAPI
        {
            get
            {
                if (!string.IsNullOrWhiteSpace(RequestURIProducao) || !string.IsNullOrWhiteSpace(RequestURIHomologacao))
                {
                    return true;
                }

                return false;
            }
        }

        /// <summary>
        /// Propriedade para habilitar o uso de usuário e senha para consumo pela API
        /// </summary>
        public bool LoginConexao { get; set; }

        /// <summary>
        /// Utilizar canonicalização exclusiva (Exclusive C14N) na assinatura digital. Use true para web services que trafegam o XML dentro de um envelope SOAP, como o IssWebWSNacional (Fiorilli). (default == False)
        /// </summary>
        public bool AssinaCanonicalizacaoExclusiva { get; set; } = false;

        /// <summary>
        /// Propriedade para habilitar o uso de certificado digital (default == True)
        /// </summary>
        public bool UsaCertificadoDigital { get; set; } = true;

        /// <summary>
        /// Propriedade para habilitar a conversao de alguma configuração para Base64 antes do envio (default == True)
        /// </summary>
        public bool ConverteSenhaBase64 { get; set; } = false;

        /// <summary>
        /// Tipo de Algorítimo que deve ser utilizado na assinatura do XML. O padrão é SHA1, mas tem web-services que exigem SHA256.
        /// </summary>
        public AlgorithmType SignatureAlgorithmType { get; set; } = AlgorithmType.Sha1;

        /// <summary>
        /// Método de solicitação da API
        /// </summary>
        public string MetodoAPI { get; set; }

        /// <summary>
        /// String do Soap para envio para o webservice;
        /// </summary>
        /// <example>
        /// Exemplo de conteúdo que deve ser inserido nesta propriedade:
        ///
        ///    <![CDATA[<soap:Envelope xmlns:soap="http://www.w3.org/2003/05/soap-envelope" xmlns:xsi="http://www.w3.org/2001/XMLSchema-instance" xmlns:xsd="http://www.w3.org/2001/XMLSchema"><soap:Header>{xmlHeader}</soap:Header><soap:Body><nfeDadosMsg xmlns="{ActionWeb}">{xmlBody}</nfeDadosMsg></soap:Body></soap:Envelope>]]>
        ///
        ///    Onde estiver {xmlHeader} o conteúdo será substituído pelo XML do header em tempo de execução
        ///    Onde estiver {ActionWeb} o conteúdo será substituído pelo WebAction em tempo de execução
        ///    Onde estiver {xmlBody} o conteúdo será substituído pelo XML do Body em tempo de execução
        ///
        ///    Deixe o conteúdo em branco para utilizar um soap padrão.
        /// </example>
        public string WebSoapString { get; set; }

        private string _webSoapStringHomologacao;

        /// <summary>
        /// String do Soap para envio para o webservice;
        /// </summary>
        /// <example>
        /// Exemplo de conteúdo que deve ser inserido nesta propriedade:
        ///
        ///    <![CDATA[<soap:Envelope xmlns:soap="http://www.w3.org/2003/05/soap-envelope" xmlns:xsi="http://www.w3.org/2001/XMLSchema-instance" xmlns:xsd="http://www.w3.org/2001/XMLSchema"><soap:Header>{xmlHeader}</soap:Header><soap:Body><nfeDadosMsg xmlns="{ActionWeb}">{xmlBody}</nfeDadosMsg></soap:Body></soap:Envelope>]]>
        ///
        ///    Onde estiver {xmlHeader} o conteúdo será substituído pelo XML do header em tempo de execução
        ///    Onde estiver {ActionWeb} o conteúdo será substituído pelo WebAction em tempo de execução
        ///    Onde estiver {xmlBody} o conteúdo será substituído pelo XML do Body em tempo de execução
        ///
        ///    Deixe o conteúdo em branco para utilizar um soap padrão.
        /// </example>
        public string WebSoapStringHomologacao
        {
            get
            {
                if (string.IsNullOrWhiteSpace(_webSoapStringHomologacao))
                {
                    return WebSoapString;
                }
                else
                {
                    return _webSoapStringHomologacao;
                }
            }
            set => _webSoapStringHomologacao = value;
        }

        private string _webSoapStringProducao;

        /// <summary>
        /// String do Soap para envio para o webservice;
        /// </summary>
        /// <example>
        /// Exemplo de conteúdo que deve ser inserido nesta propriedade:
        ///
        ///    <![CDATA[<soap:Envelope xmlns:soap="http://www.w3.org/2003/05/soap-envelope" xmlns:xsi="http://www.w3.org/2001/XMLSchema-instance" xmlns:xsd="http://www.w3.org/2001/XMLSchema"><soap:Header>{xmlHeader}</soap:Header><soap:Body><nfeDadosMsg xmlns="{ActionWeb}">{xmlBody}</nfeDadosMsg></soap:Body></soap:Envelope>]]>
        ///
        ///    Onde estiver {xmlHeader} o conteúdo será substituído pelo XML do header em tempo de execução
        ///    Onde estiver {ActionWeb} o conteúdo será substituído pelo WebAction em tempo de execução
        ///    Onde estiver {xmlBody} o conteúdo será substituído pelo XML do Body em tempo de execução
        ///
        ///    Deixe o conteúdo em branco para utilizar um soap padrão.
        /// </example>
        public string WebSoapStringProducao
        {
            get
            {
                if (string.IsNullOrWhiteSpace(_webSoapStringProducao))
                {
                    return WebSoapString;
                }
                else
                {
                    return _webSoapStringProducao;
                }
            }
            set => _webSoapStringProducao = value;
        }

        /// <summary>
        /// Compactar a mensagem (XML) com GZIP para ser enviado ao webservice?
        /// </summary>
        public bool GZIPCompress { get; set; } = false;

        /// <summary>
        /// Versão do SOAP utilizada pelo webservice
        /// </summary>
        public string WebSoapVersion { get; set; }

        /// <summary>
        /// Nome da tag de retorno do serviço
        /// </summary>
        public string WebTagRetorno { get; set; }

        /// <summary>
        /// Nome da tag de retorno do serviço
        /// </summary>
        public string WebTagRetornoHomologacao { get; set; }

        /// <summary>
        /// Encoding do XML retornado pelo webservice (Padrão é UTF-8, mas tem webservices que retornam em encodings diferentes, para estes tem que definir para que os caracteres fiquem corretos.)
        /// </summary>
        public string WebEncodingRetorno { get; set; }

        /// <summary>
        /// Token de acesso ao webservice/api do município
        /// </summary>
        public string MunicipioToken { get; set; }

        /// <summary>
        /// Data de validade do token de acesso ao webservice/api do município
        /// </summary>
        public DateTime MunicipioTokenValidade { get; set; }

        /// <summary>
        /// Token de acesso ao soap do município
        /// </summary>
        public string TokenSoap { get; set; }

        /// <summary>
        /// Usuário de acesso ao webservice/api do município
        /// </summary>
        public string MunicipioUsuario { get; set; }

        /// <summary>
        /// Senha de acesso ao webservice/api do município
        /// </summary>
        public string MunicipioSenha { get; set; }

        /// <summary>
        /// Protocolo retornado pela prefeitura para consulta posterior da NFS-e.
        /// </summary>
        public string ProtocoloNFSe { get; set; }

        /// <summary>
        /// ClientID para gerar token (no momento, apenas Padrão AGILI)
        /// </summary>
        public string ClientID { get; set; }

        /// <summary>
        /// ClientSecret para gerar token (no momento, apenas Padrão AGILI) 
        /// </summary>
        public string ClientSecret { get; set; }

        /// <summary>
        /// Token AACBS obtido pelo consumidor e com validade controlada por ele.
        /// Quando informado, evita autenticação auxiliar automática; não inclui o prefixo Bearer.
        /// Disponível na API .NET. Consumidores COM utilizam ClientID/ClientSecret e a autenticação integrada.
        /// </summary>
#if INTEROP
        [ComVisible(false)]
#endif
        [System.Xml.Serialization.XmlIgnore]
        public string AACBSToken { get; set; }

        /// <summary>
        /// Provedor utilizado para os serviços do CIOT. O padrão é a integração direta com a ANTT.
        /// </summary>
        public ProvedorCIOT ProvedorCIOT { get; set; } = ProvedorCIOT.ANTT;

        /// <summary>
        /// Hash de identificação do integrador fornecido pela eFrete.
        /// </summary>
        public string EFreteIntegrador { get; set; }

        /// <summary>
        /// Usuário utilizado para autenticação na eFrete.
        /// </summary>
        public string EFreteUsuario { get; set; }

        /// <summary>
        /// Senha utilizada para autenticação na eFrete.
        /// </summary>
        public string EFreteSenha { get; set; }

        /// <summary>
        /// Token de autenticação da eFrete. Quando não informado, pode ser obtido automaticamente pelas credenciais.
        /// </summary>
        public string EFreteToken { get; set; }

        /// <summary>
        /// Tipo do Evento do EFDReinf
        /// </summary>
        public string TipoEventoEFDReinf { get; set; }

        /// <summary>
        /// Número do protocolo retornado no envio do lote do REINF
        /// </summary>
        public string NumeroProtocolo { get; set; }

        private int _TimeOutWebServiceConnect;

        /// <summary>
        /// Tempo, em milissegundos, para aguardar resposta dos WebServices. (default = 60000)
        /// </summary>
        public int TimeOutWebServiceConnect
        {
            get => _TimeOutWebServiceConnect <= 0 ? (_TimeOutWebServiceConnect = 60000) : _TimeOutWebServiceConnect;
            set => _TimeOutWebServiceConnect = value;
        }

        /// <summary>
        /// Buscar o arquivo de configuração na pasta base definida na propriedade "PastaDLL"? (true or false)
        /// Se existir o arquivo de configuração, da SEFAZ ou Prefeitura, na pasta definida na propriedade "PastaDLL", a DLL vai priorizar buscar as informações deste arquivo. 
        /// Muito útil quando a SEFAZ ou Prefeitura muda as configurações dos web-services sem aviso prévio, com isso podemos fazer os ajustes no XML de configuração rapidamente e 
        /// colocar o arquivo na pasta em questão que a DLL assuma as novas orientações sem precisar atualizar a DLL.
        /// Ativar esta configuração pode deixar a rotina, fração de segundos, mais lenta, pois vai fazer um acesso ao HD em busca do arquivo.
        /// Quando não ativamos esta propriedade a DLL continua buscando o arquivo de configuração somente nos recursos embutidos da mesma, e isso é muito rápido pois trabalha unicamente na memória.
        /// </summary>
        public bool BuscarConfiguracaoPastaBase { get; set; }

        private string _PastaDLL = string.Empty;

        /// <summary>
        /// Por padrão é a pasta base onde a DLL está instalada de onde está sendo executada, mas o desenvolvedor pode mudar esta pasta definindo a que lhe for melhor.
        /// </summary>
        public string PastaArquivoConfiguracao
        {
            get
            {
                if (string.IsNullOrWhiteSpace(_PastaDLL))
                {
                    _PastaDLL = System.IO.Path.GetDirectoryName(System.AppDomain.CurrentDomain.BaseDirectory);
                }

                return _PastaDLL;
            }

            set => _PastaDLL = value;
        }

        /// <summary>
        /// Versão da configuração definido no XML de configurações da UF ou Município
        /// Esta versão só vai existir se a configuração foi alterada e o ERP deseja usar ela na pasta sem precisar atualizar a DLL.
        /// A DLL vai verificar se a versão da configuração que está na pasta é maior que a versão da DLL, se for, vai priorizar o que está na pasta, caso contrário vai pegar a configuração embutida na DLL, pois é mais atual.
        /// Tag que deve ser informada no arquivo de configuração: Exemplo:
        /// 
        /// AC.XML
        /// 
        /// &lt;?xml version="1.0" encoding="utf-8"?&gt;
        /// &lt;Configuracoes&gt;
        ///     &lt;VersaoConfiguracao&gt;202312061103&lt;/VersaoConfiguracao&gt;
        ///     &lt;Heranca&gt;SVRS.xml&lt;/Heranca&gt;
        /// &lt;/Configuracoes&gt;
        /// 
        /// Formato deve ser conforme acima: ano com 4 dígitos + mês com 2 dígitos (zeros a esquerda) + dia com 2 dígitos (zeros a esquerda) + horas com 2 dígitos (zeros a esquerda) + minutos com 2 dígitos (zeros a esquerda)
        /// </summary>
        public string VersaoConfiguracao { get; set; }

        /// <summary>
        /// Versão do QRCode da NFCe utilizado para gerar o QRCode da NFCe
        /// 2 = Versão 2 do QRCode NFCe (Padrão Nacional)
        /// 3 = Versão 3 do QRCode NFCe (Padrão Nacional)
        /// </summary>
        public int VersaoQRCodeNFCe { get; set; } = 3;

        /// <summary>
        /// Cookie (caso exista)
        /// IPM v2.8: Após efetuar a primeira requisição na aplicação (seja de emissão ou de cancelamento),
        /// poderá ser obtida a informação referente à sessão.Em seguida, para as próximas requisições,
        /// deve-se passar junto ao cabeçalho a informação de Cookie, juntamente com o identificador de
        /// sessão.
        /// Este parâmetro é de extrema importação, ele faz com que o tempo de emissão da NFS -e
        /// reduza consideravelmente, pois não é necessário criar uma sessão para cada emissão.
        /// </summary>
        public string Cookie { get; set; }

        #endregion Public Properties

        #region Public Methods

        /// <summary>
        /// Carregar do XML que contem configurações e atribuir o conteúdo nas propriedades da classe
        /// </summary>
        /// <param name="nomeTagServico">Nome da tag do serviço que será consumido</param>
        public void Load(string nomeTagServico) => Carregar(nomeTagServico, null);

        private (string Nome, string Versao, int Codigo, TipoAmbiente Ambiente)? rotaNacionalCarregada;

        internal object ConsultaNacionalPreparada { get; set; }

        internal bool EhConsultaNacional(string nomeTagServico) => PadraoNFSe == PadraoNFSe.NACIONAL &&
            nomeTagServico?.StartsWith("Consulta", StringComparison.Ordinal) == true;

        private bool EhEmissaoNacional(string nomeTagServico) => PadraoNFSe == PadraoNFSe.NACIONAL &&
            (nomeTagServico == nameof(NFSe.GerarNfse) || nomeTagServico == NFSe.GerarNfse.NomeOperacaoJudicial);

        internal bool EhEnvioEventoNacional(string nomeTagServico) => PadraoNFSe == PadraoNFSe.NACIONAL &&
            (nomeTagServico == nameof(NFSe.CancelarNfse) || nomeTagServico == nameof(NFSe.RecepcionarEvento));

        internal bool RotaNacionalCarregada(string nomeTagServico, string versao) =>
            SchemaVersao == versao && rotaNacionalCarregada == (nomeTagServico, versao, CodigoConfig, TipoAmbiente);

        internal string ObterUriEmissaoNacional102()
        {
            var homologacao = TipoAmbiente == TipoAmbiente.Homologacao;
            var uri = homologacao ? RequestURIHomologacao : RequestURIProducao;
            if (string.IsNullOrWhiteSpace(uri))
            {
                var ambiente = homologacao ? "homologação" : "produção";
                throw new Exception($"O endpoint de emissão da NFS-e Nacional 1.02 não está configurado para o ambiente de {ambiente}.");
            }

            return uri;
        }

        internal string ObterVersaoEmissaoNacional(string nomeTagServico, XmlDocument xml)
        {
            if (!EhEmissaoNacional(nomeTagServico) || xml?.DocumentElement == null)
            {
                return null;
            }

            return ValidarEstruturaXML.DefinirVersaoNFSe(xml, PadraoNFSe, CodigoMunicipio);
        }

        internal string ObterVersaoConsultaOuEventoNacional(string nomeTagServico, XmlDocument xml)
        {
            var raiz = xml?.DocumentElement;
            if (raiz == null || (!EhConsultaNacional(nomeTagServico) && !EhEnvioEventoNacional(nomeTagServico)))
            {
                return null;
            }

            return string.IsNullOrWhiteSpace(SchemaVersao) ||
                !string.IsNullOrWhiteSpace(raiz.GetAttribute("versao")) ||
                !string.IsNullOrWhiteSpace(raiz.GetAttribute("Versao"))
                ? ValidarEstruturaXML.DefinirVersaoNFSe(xml, PadraoNFSe, CodigoMunicipio)
                : SchemaVersao;
        }

        internal void Carregar(string nomeTagServico, XmlDocument conteudoNFSe, bool permitirConsultaCadastroSemRota = false)
        {
            NomeTagServico = nomeTagServico;

            if (CodigoConfig != 0)
            {
                var doc = new XmlDocument();
                doc.Load(LoadXmlConfig(Configuration.ArquivoConfigGeral));

                var listConfiguracoes = doc.GetElementsByTagName("Configuracoes");

                foreach (XmlNode nodeConfiguracoes in listConfiguracoes)
                {
                    var elementConfiguracoes = (XmlElement)nodeConfiguracoes;
                    var listArquivos = elementConfiguracoes.GetElementsByTagName("Arquivo");

                    foreach (var nodeArquivos in listArquivos)
                    {
                        var elementArquivos = (XmlElement)nodeArquivos;

                        if (elementArquivos.GetAttribute("ID") != CodigoConfig.ToString())
                        {
                            continue;
                        }

                        Nome = elementArquivos.GetElementsByTagName("Nome")[0].InnerText;
                        NomeUF = elementArquivos.GetElementsByTagName("UF")[0].InnerText;
                        PadraoNFSe = PadraoNFSe.None;

                        if (XMLUtility.TagExist(elementArquivos, "PadraoNFSe"))
                        {
                            try
                            {
                                PadraoNFSe = (PadraoNFSe)Enum.Parse(typeof(PadraoNFSe), XMLUtility.TagRead(elementArquivos, "PadraoNFSe"));
                            }
                            catch (Exception)
                            {
                                throw new Exception("Caro desenvolvedor, você esqueceu de definir no enumerador \"PadraoNFSe\" o tipo " + XMLUtility.TagRead(elementArquivos, "PadraoNFSe") + " e eu não tenho como resolver esta encrenca. Por favor, va lá e defina.");
                            }
                        }

                        var emissaoNacional = EhEmissaoNacional(nomeTagServico);
                        SchemaVersao = (emissaoNacional
                            ? ObterVersaoEmissaoNacional(nomeTagServico, conteudoNFSe)
                            : ObterVersaoConsultaOuEventoNacional(nomeTagServico, conteudoNFSe)) ?? SchemaVersao;

                        if (emissaoNacional)
                        {
                            RequestURI = null;
                        }

                        if (SchemaVersao == "1.02" && (emissaoNacional || EhEnvioEventoNacional(nomeTagServico)))
                        {
                            // Recarrega a rota do serviço da versão selecionada.
                            RequestURI = RequestURIProducao = RequestURIHomologacao = null;
                            WebEnderecoProducao = WebEnderecoHomologacao = null;
                        }

                        if (permitirConsultaCadastroSemRota)
                        {
                            // A configuração pode ser reaproveitada em outra UF.
                            WebEnderecoProducao = WebEnderecoHomologacao = null;
                        }

                        LerXmlConfigEspecifico(GetConfigFile(elementArquivos.GetElementsByTagName("ArqConfig")[0].InnerText),
                            permitirConsultaCadastroSemRota);

                        break;
                    }
                }

                if (string.IsNullOrWhiteSpace(Nome))
                {
                    throw new Exception((CodigoConfig.ToString().Length <= 2 ? "Unidade Federativa" : "Município") + " (" + CodigoConfig + ") não está implementado na DLL Unimake.DFe. Entre em contato com o suporte para solicitar a implementação.");
                }
            }
        }

        /// <summary>
        /// Carrega uma configuração específica do DFe diretamente pelo nome do arquivo embutido.
        /// </summary>
        /// <param name="nomeTagServico">Nome da tag do serviço que será consumido.</param>
        /// <param name="arquivoConfiguracao">Nome do arquivo de configuração dentro da pasta do DFe.</param>
        public void Load(string nomeTagServico, string arquivoConfiguracao)
        {
            if (string.IsNullOrWhiteSpace(arquivoConfiguracao))
            {
                Load(nomeTagServico);
                return;
            }

            NomeTagServico = nomeTagServico;
            LerXmlConfigEspecifico(GetConfigFile(arquivoConfiguracao));
        }

        #endregion
    }

    /// <summary>
    /// Urls para Consult de Recibos REINF
    /// </summary>
    public class UrlsRecibosEventos
    {
        /// <summary>
        /// Tipo do Evento do EFDReinf
        /// </summary>
        public string Tipo { get; set; }

        /// <summary>
        /// Url primária para consulta do recibo.
        /// </summary>
        public string UrlReciboPrimaria { get; set; }

        /// <summary>
        /// Url secundária para consulta do recibo. (Evento 4010 e 4020)
        /// </summary>
        public string UrlReciboSecundaria { get; set; }

    }
}
