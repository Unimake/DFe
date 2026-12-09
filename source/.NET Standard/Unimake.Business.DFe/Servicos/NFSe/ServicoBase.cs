#if INTEROP
using System.Runtime.InteropServices;
#endif
using System;
using System.Collections.Generic;
using System.IO;
using System.Net.Http;
using System.Text;
using System.Text.RegularExpressions;
using System.Xml;
using Unimake.Business.DFe.ConsumirServico.Builders;
using Unimake.Business.DFe.Security;
using Unimake.Business.DFe.Utility;
using Unimake.Business.DFe.Xml.NFSe.NACIONAL;
using Unimake.Exceptions;

namespace Unimake.Business.DFe.Servicos.NFSe
{
    /// <summary>
    /// Classe base para os serviços da NFSe
    /// </summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Servicos.NFSe.ServicoBase")]
    [ComVisible(true)]
#endif
    public abstract class ServicoBase : Servicos.ServicoBase
    {
        /// <summary>
        /// Construtor
        /// </summary>
        protected ServicoBase() : base() { }

        private (string Nome, Servico Operacao, string Versao, object Identificador)? consultaNacional;

        /// <summary>
        /// Obtém o nome da tag do serviço que deve ser carregada do arquivo de configuração da NFSe.
        /// </summary>
        /// <returns>Nome da tag do serviço.</returns>
        protected virtual string ObterNomeTagServico() => GetType().Name;

        /// <summary>
        /// Definir configurações específicas da NFSe
        /// </summary>
        protected override void DefinirConfiguracao()
        {
            //Esta linha irá carregar as informações referentes ao município.
            var nomeServico = ObterNomeTagServico();
            Configuracoes.Carregar(nomeServico, ConteudoXML);

            //Depois de carregar as configurações
            switch (Configuracoes.PadraoNFSe)
            {
                case PadraoNFSe.ABASE:
                case PadraoNFSe.GINFES:
                case PadraoNFSe.EQUIPLANO:
                case PadraoNFSe.WEBFISCO:
                    PadroesConfigUnica();
                    break;

                case PadraoNFSe.IPM:
                    IPM();
                    break;

                case PadraoNFSe.NACIONAL:
                    NACIONAL(nomeServico);
                    if (Configuracoes.EhConsultaNacional(nomeServico) &&
                        Configuracoes.RotaNacionalCarregada(nomeServico, Configuracoes.SchemaVersao))
                    {
                        var identificador = new object();
                        consultaNacional = (nomeServico, Configuracoes.Servico, Configuracoes.SchemaVersao, identificador);
                        Configuracoes.ConsultaNacionalPreparada = identificador;
                    }

                    break;

                case PadraoNFSe.CENTI:
                    if (Configuracoes.Servico == Servico.NFSeConsultarNfse && Configuracoes.SchemaVersao == "1.01")
                    {
                        NACIONAL();
                    }
                    break;

                case PadraoNFSe.HM2SOLUCOES:
                    AuthorizationBasic();
                    break;

                case PadraoNFSe.SIGCORP:
                    SIGCORP();
                    break;

                case PadraoNFSe.GIAP:
                    GIAP();
                    break;

                case PadraoNFSe.EL:
                    EL();
                    break;

                case PadraoNFSe.EGOVERNEISS:
                    EGOVERNEISS();
                    break;

                case PadraoNFSe.PRONIM:
                    PRONIM();
                    break;

                case PadraoNFSe.GIF:
                    GIF();
                    break;

                case PadraoNFSe.SIMPLISS:
                    if (Configuracoes.SchemaVersao == "1.01")
                    {
                        SIMPLISS();
                        break;
                    }
                    break;

                case PadraoNFSe.SMARAPD:
                    SMARAPD();
                    break;

                case PadraoNFSe.RLZ_INFORMATICA:

                    if (Configuracoes.SchemaVersao == "1.01")
                    {
                        RLZ_INFORMATICA();
                    }

                    break;

                case PadraoNFSe.BETHA_CLOUD:
                    BETHA_CLOUD();
                    break;

                case PadraoNFSe.DSF:
                    if (Configuracoes.SchemaVersao == "1.01")
                    {
                        DSF();
                    }
                    break;

            }
            Configuracoes.Definida = true;
            base.DefinirConfiguracao();
        }

        #region Configurações separadas por PadrãoNFSe

        #region IPM

        private void IPM()
        {
            AuthorizationBasic();

            switch (Configuracoes.SchemaVersao)
            {
                case "2.04":
                    //Remover a linha <?xml version="1.0" encoding="utf-8"?> do XML, pois o webservice do IPM 2.04 não aceita esta linha no corpo do XML.
                    var xmlBody = ConteudoXML.OuterXml;
                    if (xmlBody.IndexOf("?>") >= 0)
                    {
                        xmlBody = xmlBody.Substring(xmlBody.IndexOf("?>") + 2);
                        ConteudoXML.LoadXml(xmlBody);
                    }
                    break;
            }
        }

        #endregion IPM

        #region SMARAPD

        private void SMARAPD()
        {
            bool isConsulta = Configuracoes.Servico == Servico.NFSeConsultarNfsePorRps ||
                              Configuracoes.Servico == Servico.NFSeConsultarNfse ||
                              Configuracoes.Servico == Servico.NFSeConsultarNfsePDF ||
                              Configuracoes.Servico == Servico.NFSeConsultarNfsePDF;

            bool isConsultaEventosNfse = Configuracoes.Servico == Servico.NFSeConsultarEventosDiversos;

            if (isConsulta && !string.IsNullOrWhiteSpace(Configuracoes.RequestURI) && Configuracoes.RequestURI.Contains("{Chave}"))
            {
                var startIndex = ConteudoXML.OuterXml.IndexOf("Id=\"") + 7;
                var endIndex = ConteudoXML.OuterXml.IndexOf("\"", startIndex);
                var chave = ConteudoXML.OuterXml.Substring(startIndex, (endIndex - startIndex));
                Configuracoes.RequestURI = Configuracoes.RequestURI.Replace("{Chave}", chave);
            }
            else if (isConsultaEventosNfse && !string.IsNullOrWhiteSpace(Configuracoes.RequestURI))
            {
                if (Configuracoes.RequestURI.Contains("{chNFSe}"))
                {
                    var chNFSe = GetXMLElementInnertext("chNFSe");
                    Configuracoes.RequestURI = Configuracoes.RequestURI.Replace("{chNFSe}", chNFSe);
                }
                if (Configuracoes.RequestURI.Contains("{tipoEvento}"))
                {
                    var tipoEvento = GetXMLElementInnertext("tipoEvento");
                    Configuracoes.RequestURI = Configuracoes.RequestURI.Replace("{tipoEvento}", tipoEvento);
                }
                if (Configuracoes.RequestURI.Contains("{numSeqEvento}"))
                {
                    var numSeqEvento = GetXMLElementInnertext("numSeqEvento");
                    Configuracoes.RequestURI = Configuracoes.RequestURI.Replace("{numSeqEvento}", numSeqEvento);
                }
            }
        }

        #endregion SMARAPD

        #region RLZ_INFORMATICA

        private void RLZ_INFORMATICA()
        {
            var URI = Configuracoes.RequestURI;

            var startIndex = ConteudoXML.OuterXml.IndexOf("Id=\"") + 7;
            var endIndex = ConteudoXML.OuterXml.IndexOf("\"", startIndex);
            var chave = ConteudoXML.OuterXml.Substring(startIndex, (endIndex - startIndex));
            Configuracoes.RequestURI = Configuracoes.RequestURI.Replace("{Chave}", chave);
        }

        #endregion RLZ_INFORMATICA

        #region NACIONAL

        private void NACIONAL(string nomeServico = null)
        {
            Configuracoes.RequestURI = Configuracoes.TipoAmbiente == TipoAmbiente.Homologacao ? Configuracoes.RequestURIHomologacao : Configuracoes.RequestURIProducao;

            // Substitui todos os placeholders {tag} na URL pelo valor do elemento XML de mesmo nome.
            // Novos serviços com placeholders na URL são suportados automaticamente sem alteração aqui.
            foreach (Match match in Regex.Matches(Configuracoes.RequestURI, @"\{(\w+)\}"))
            {
                var tagName = match.Groups[1].Value;
                var value = tagName == "chNFSe" && Configuracoes.SchemaVersao == "1.02" &&
                    Configuracoes.EhEnvioEventoNacional(nomeServico)
                    ? ConteudoXML.DocumentElement?["infPedReg", NfseNs.Ns]?["chNFSe", NfseNs.Ns]?.InnerText
                    : GetXMLElementInnertext(tagName);
                if (value != null)
                    Configuracoes.RequestURI = Configuracoes.RequestURI.Replace(match.Value, value);
            }

            // Fallback: se {Chave} não foi resolvido por elemento XML, extrai do atributo Id do XML
            if (Configuracoes.RequestURI.Contains("{Chave}"))
            {
                var startIndex = ConteudoXML.OuterXml.IndexOf("Id=\"") + 7;
                var endIndex = ConteudoXML.OuterXml.IndexOf("\"", startIndex);
                var chave = ConteudoXML.OuterXml.Substring(startIndex, endIndex - startIndex);
                Configuracoes.RequestURI = Configuracoes.RequestURI.Replace("{Chave}", chave);
            }

            // Serviço NSU: parâmetros opcionais adicionados como query string ao final da URL
            if (Configuracoes.Servico == Servico.NFSeConsultarDistribuicaoNFSeNSU)
            {
                var queryParams = new List<string>();

                var tipoNSU = GetXMLElementInnertext("tipoNSU");
                if (!string.IsNullOrWhiteSpace(tipoNSU))
                    queryParams.Add($"tipoNSU={Uri.EscapeDataString(tipoNSU)}");

                var lote = GetXMLElementInnertext("lote");
                if (!string.IsNullOrWhiteSpace(lote))
                    queryParams.Add($"lote={Uri.EscapeDataString(lote)}");

                var cnpjConsulta = GetXMLElementInnertext("cnpjConsulta");
                if (!string.IsNullOrWhiteSpace(cnpjConsulta))
                    queryParams.Add($"cnpjConsulta={Uri.EscapeDataString(cnpjConsulta)}");

                if (queryParams.Count > 0)
                    Configuracoes.RequestURI += "?" + string.Join("&", queryParams);
            }
        }

        #endregion NACIONAL

        #region EL

        private void EL()
        {
            var protocolo = GetXMLElementInnertext("Protocolo");
            var numeroNFSeRps = GetXMLElementInnertext("Numero");
            var cnpjCpfTomador = string.Empty;
            var cnpjCpfIntermediario = string.Empty;
            var dataInicial = string.Empty;
            var dataFinal = string.Empty;

            ConfigurarRequestURIEL();

            if (Configuracoes.Servico == Servico.NFSeConsultarNfse)
            {
                dataInicial = GetXMLElementInnertext("DataInicial");
                dataFinal = GetXMLElementInnertext("DataFinal");

                var tomador = ConteudoXML.GetElementsByTagName("Tomador");
                var intermediario = ConteudoXML.GetElementsByTagName("IntermediarioServico");

                if (tomador.Count > 0)
                {
                    foreach (XmlNode nodeTomador in tomador)
                    {
                        cnpjCpfTomador = nodeTomador.FirstChild.InnerText;
                    }
                }

                if (intermediario.Count > 0)
                {
                    foreach (XmlNode nodeIntermediario in intermediario)
                    {
                        cnpjCpfIntermediario = nodeIntermediario.FirstChild.InnerText;
                    }
                }
            }


            Configuracoes.WebSoapString = Configuracoes.WebSoapString.Replace("{MunicipioUsuario}", Configuracoes.MunicipioUsuario)
                                                                     .Replace("{MunicipioSenha}", Configuracoes.MunicipioSenha)
                                                                     .Replace("{numeroProtocolo}", protocolo)
                                                                     .Replace("{numeroNFSeRps}", numeroNFSeRps)
                                                                     .Replace("{dataInicial}", dataInicial)
                                                                     .Replace("{dataFinal}", dataFinal)
                                                                     .Replace("{cnpjCpfTomador}", cnpjCpfTomador)
                                                                     .Replace("{cnpjCpfIntermediario}", cnpjCpfIntermediario);

        }

        private void ConfigurarRequestURIEL()
        {
            if (string.IsNullOrWhiteSpace(Configuracoes.RequestURI))
            {
                return;
            }

            if (Configuracoes.RequestURI.Contains("{token}"))
            {
                var token = Configuracoes.MunicipioToken;
                Configuracoes.RequestURI = Configuracoes.RequestURI.Replace("{token}", token);
            }

            foreach (Match match in Regex.Matches(Configuracoes.RequestURI, @"\{(\w+)\}"))
            {
                var tagName = match.Groups[1].Value;
                var value = ObterValorParametroRequestURIEL(tagName);

                if (!string.IsNullOrWhiteSpace(value))
                {
                    Configuracoes.RequestURI = Configuracoes.RequestURI.Replace(match.Value, value);
                }
            }
        }

        private string ObterValorParametroRequestURIEL(string tagName)
        {
            var value = GetXMLElementInnertext(tagName);

            if (!string.IsNullOrWhiteSpace(value))
            {
                return value;
            }

            if (string.Equals(tagName, "chaveAcesso", StringComparison.OrdinalIgnoreCase))
            {
                return GetXMLElementInnertext("chNFSe");
            }

            if (string.Equals(tagName, "Chave", StringComparison.OrdinalIgnoreCase))
            {
                return ObterChavePeloIdEL();
            }

            return value;
        }

        private string ObterChavePeloIdEL()
        {
            var nodeList = ConteudoXML.GetElementsByTagName("infDPS");

            if (Configuracoes.Servico != Servico.NFSeConsultarNfsePorRps)
            {
                nodeList = ConteudoXML.GetElementsByTagName("infNFSe");
            }

            if (nodeList == null || nodeList.Count == 0)
            {
                return null;
            }

            var element = nodeList[0] as XmlElement;
            var id = element?.GetAttribute("Id");

            if (string.IsNullOrWhiteSpace(id))
            {
                return null;
            }

            if (Configuracoes.Servico == Servico.NFSeConsultarNfsePorRps)
            {
                return id;
            }

            return (id.StartsWith("NFS", StringComparison.OrdinalIgnoreCase) || id.StartsWith("DPS", StringComparison.OrdinalIgnoreCase)) ? id.Substring(3) : id;
        }

        #endregion EL

        #region EGOVERNEISS
        private void EGOVERNEISS()
        {
            //Para o EGOVERNEISS, temos que alterar a tag "Homologação" para true ou false dependendo do que for o ambiente.
            switch (Configuracoes.Servico)
            {
                case Servico.NFSeEnvioRps:
                    var xmlBodyNotaFiscal = GetXmlElementOuterXml("NotaFiscal");

                    Configuracoes.WebSoapString = Configuracoes.WebSoapString.Replace("{xmlBodyNotaFiscal}", xmlBodyNotaFiscal);

                    break;

                case Servico.NFSeEnvioLoteRps:
                    var xmlBodyNotas = GetXmlElementOuterXml("Notas");

                    Configuracoes.WebSoapString = Configuracoes.WebSoapString.Replace("{xmlBodyNotas}", xmlBodyNotas);

                    break;


                case Servico.NFSeCancelarNfse:
                    var chaveAutenticacao = GetXMLElementInnertext("ChaveAutenticacao");
                    var homologacao = GetXMLElementInnertext("Homologacao");
                    var motivo = string.Empty;
                    var numeroNota = GetXMLElementInnertext("NumeroNota");

                    Configuracoes.WebSoapString = Configuracoes.WebSoapString.Replace("{chaveAutenticacao}", chaveAutenticacao)
                                                                     .Replace("{homologacao}", homologacao)
                                                                     .Replace("{motivo}", motivo)
                                                                     .Replace("{numeroNota}", numeroNota);

                    break;

            }
        }


        #endregion EGOVERNEISS

        #region GIAP

        private void GIAP()
        {
            Configuracoes.MunicipioToken = Configuracoes.MunicipioUsuario + "-" + Configuracoes.MunicipioSenha;

        }

        #endregion GIAP

        #region PRONIM

        /// <summary>
        /// Processa os parâmetros e ajusta a URL para o padrão PRONIM.
        /// </summary>
        public void PRONIM()
        {
            if (Configuracoes.Servico == Servico.NFSeConsultarNfsePorRps && Configuracoes.SchemaVersao == "1.01")
            {
                var idNodeList = ConteudoXMLAssinado.GetElementsByTagName("infDPS", "http://www.sped.fazenda.gov.br/nfse");

                if (idNodeList == null || idNodeList.Count == 0)
                {
                    throw new Exception("Elemento infDPS não encontrado no XML da DPS.");
                }

                var infDps = (XmlElement)idNodeList[0];

                var id = infDps.GetAttribute("Id");

                if (string.IsNullOrWhiteSpace(id))
                {
                    throw new Exception("Atributo Id da DPS não encontrado.");
                }

                if (!id.StartsWith("DPS"))
                {
                    throw new Exception("Atributo Id não inicia com 'DPS'.");
                }

                var chave = id.Substring(3);
                var documentoDps = chave.Substring(8, 14);
                var serieDps = chave.Substring(22, 5);
                var numeroDps = Convert.ToInt64(chave.Substring(27, 15)).ToString();

                // 4 — Substituir placeholders
                Configuracoes.RequestURI = Configuracoes.RequestURI
                    .Replace("{documento}", documentoDps)
                    .Replace("{serie}", serieDps)
                    .Replace("{numero}", numeroDps);
            }

            if (Configuracoes.Servico == Servico.NFSeConsultarNfse)
            {
                Console.WriteLine(ConteudoXMLAssinado.OuterXml);

                var idNodeList = ConteudoXMLAssinado.GetElementsByTagName("infNFSe", "http://www.sped.fazenda.gov.br/nfse");

                if (idNodeList == null || idNodeList.Count == 0)
                {
                    throw new Exception("Elemento infNFSe não encontrado no XML da NFSe.");
                }

                var infNFSe = (XmlElement)idNodeList[0];

                string id = infNFSe.GetAttribute("Id");

                if (string.IsNullOrWhiteSpace(id))
                {
                    throw new Exception("Atributo Id da NFSe não encontrado.");
                }

                string chave = id;

                // 4 — Substituir placeholders
                Configuracoes.RequestURI = Configuracoes.RequestURI.Replace("{Chave}", id);
            }
        }
        #endregion PRONIM

        #region GIF
        /// <summary>
        /// Definindo configurações padrão GIF
        /// </summary>
        public void GIF()
        {
            var URI = Configuracoes.RequestURI;

            if (URI != null)
            {
                if (Configuracoes.Servico == Servico.NFSeCancelarNfse)
                {
                    Configuracoes.RequestURI = Configuracoes.RequestURI.Replace("{Chave}", GetXMLElementInnertext("chNFSe"));
                    return;
                }
                else if (Configuracoes.Servico == Servico.NFSeConsultarNfsePorRps)
                {
                    var startIndex = ConteudoXML.OuterXml.IndexOf("Id=\"") + 4;
                    var endIndex = ConteudoXML.OuterXml.IndexOf("\"", startIndex);
                    var chave = ConteudoXML.OuterXml.Substring(startIndex, (endIndex - startIndex));
                    Configuracoes.RequestURI = Configuracoes.RequestURI.Replace("{Chave}", chave);
                    return;
                }
                else
                {
                    var startIndex = ConteudoXML.OuterXml.IndexOf("Id=\"") + 7;
                    var endIndex = ConteudoXML.OuterXml.IndexOf("\"", startIndex);
                    var chave = ConteudoXML.OuterXml.Substring(startIndex, (endIndex - startIndex));
                    Configuracoes.RequestURI = Configuracoes.RequestURI.Replace("{Chave}", chave);
                }
            }
        }
        #endregion

        #region SIMPLISS

        private void SIMPLISS()
        {
            if (Configuracoes.Servico == Servico.NFSeCancelarNfse)
            {
                var Chave = GetXMLElementInnertext("chNFSe");
                Configuracoes.RequestURI = Configuracoes.RequestURI.Replace("{Chave}", Chave);
            }

            if (Configuracoes.Servico == Servico.NFSeConsultarNfsePorRps)
            {
                var comeco = ConteudoXML.OuterXml.IndexOf("Id=\"DPS") + 4;
                var final = ConteudoXML.OuterXml.IndexOf("\"", comeco);
                var chaveDps = ConteudoXML.OuterXml.Substring(comeco, (final - comeco));
                Configuracoes.RequestURI = Configuracoes.RequestURI.Replace("{Chave}", chaveDps);
                return;
            }

            var startIndex = ConteudoXML.OuterXml.IndexOf("Id=\"") + 7;
            var endIndex = ConteudoXML.OuterXml.IndexOf("\"", startIndex);
            var chave = ConteudoXML.OuterXml.Substring(startIndex, (endIndex - startIndex));
            Configuracoes.RequestURI = Configuracoes.RequestURI.Replace("{Chave}", chave);

        }

        #endregion SIMPLISS

        #region BETHA_CLOUD

        private void BETHA_CLOUD()
        {
            bool isServicosNacional = Configuracoes.Servico == Servico.NFSeConsultarNfse ||
                                      Configuracoes.Servico == Servico.NFSeConsultarNfsePorRps;

            if (!isServicosNacional)
            {
                return;
            }
            else
            {
                var URI = Configuracoes.RequestURI;

                var startIndex = ConteudoXML.OuterXml.IndexOf("Id=\"") + 7;
                var endIndex = ConteudoXML.OuterXml.IndexOf("\"", startIndex);
                var chave = ConteudoXML.OuterXml.Substring(startIndex, (endIndex - startIndex));
                Configuracoes.RequestURI = Configuracoes.RequestURI.Replace("{Chave}", chave);
            }

        }
        #endregion BETHA_CLOUD

        #region DSF

        private void DSF()
        {
            if (Configuracoes.RequestURI.Contains("{Chave}"))
            {
                var chave = ObterChaveDSF(ConteudoXML, Configuracoes.Servico);

                Configuracoes.RequestURI = Configuracoes.RequestURI.Replace("{Chave}", chave);
            }
        }

        private static string ObterChaveDSF(XmlDocument conteudoXML, Servico servico)
        {
            if (servico == Servico.NFSeCancelarNfse)
            {
                return conteudoXML.GetElementsByTagName("chNFSe")[0]?.InnerText;
            }

            var startIndex = conteudoXML.OuterXml.IndexOf("Id=\"") + 7;
            var endIndex = conteudoXML.OuterXml.IndexOf("\"", startIndex);

            return conteudoXML.OuterXml.Substring(startIndex, endIndex - startIndex);
        }

        #endregion DSF

        #endregion Configurações separadas por PadrãoNFSe

        private void PadroesConfigUnica()
        {
            //Municípios pontuais com configuração diferente:
            //São José dos Pinhais - PR     |GINFES
            //Fortaleza - CE                |GINFES
            if (Configuracoes.CodigoMunicipio != 4125506 || Configuracoes.CodigoMunicipio != 2304400)
            {
                Configuracoes.CodigoMunicipio = (int)(CodigoPadraoNFSe)Enum.Parse(typeof(CodigoPadraoNFSe), Configuracoes.PadraoNFSe.ToString());
            }
        }

        private void AuthorizationBasic()
        {
            Configuracoes.MunicipioToken = "Basic " + Convert.ToBase64String(Encoding.UTF8.GetBytes($"{Configuracoes.MunicipioUsuario}:{Configuracoes.MunicipioSenha}"));
        }

        private void SIGCORP()
        {
            if (Configuracoes.SchemaVersao == "1.01")
            {
                AuthorizationBasic();
            }
        }

        private void ValidarConfiguracaoSIGCORP()
        {
            if (Configuracoes.PadraoNFSe != PadraoNFSe.SIGCORP || Configuracoes.SchemaVersao != "1.01")
            {
                return;
            }

            var cnpjPrestador = ObterCNPJPrestadorSIGCORP();

            if (string.IsNullOrWhiteSpace(cnpjPrestador))
            {
                throw new InvalidOperationException("O CNPJ do prestador deve ser informado no XML para o padrão SIGCORP.");
            }

            AuthorizationBasic();
            Configuracoes.Headers["X-NFSe-Prestador-CNPJ"] = cnpjPrestador;

            if (Configuracoes.Servico == Servico.NFSeGerarNfse)
            {
                var noNumeroNFSe = ConteudoXML.SelectSingleNode("//*[local-name()='infDPS']/*[local-name()='nNFSe']");
                var numeroNFSe = noNumeroNFSe?.InnerText;

                if (string.IsNullOrWhiteSpace(numeroNFSe))
                {
                    throw new InvalidOperationException("O número da NFS-e deve ser informado na DPS para o padrão SIGCORP.");
                }

                Configuracoes.Headers["X-NFSe-nNFSe"] = numeroNFSe;
                noNumeroNFSe.ParentNode.RemoveChild(noNumeroNFSe);
            }

            if (Configuracoes.Servico == Servico.NFSeConsultarNfse)
            {
                var protocolo = Configuracoes.ProtocoloNFSe;

                if (string.IsNullOrWhiteSpace(protocolo))
                {
                    protocolo = ConteudoXML.SelectSingleNode("//*[@Id]")?.Attributes?["Id"]?.Value;
                }

                if (!string.IsNullOrWhiteSpace(protocolo) &&
                    !string.IsNullOrWhiteSpace(Configuracoes.RequestURI) && Configuracoes.RequestURI.Contains("{protocolo}"))
                {
                    Configuracoes.RequestURI = Configuracoes.RequestURI.Replace(
                        "{protocolo}",
                        Uri.EscapeDataString(protocolo));
                }
            }
        }

        private string ObterCNPJPrestadorSIGCORP()
        {
            XmlNode cnpjPrestador;

            switch (Configuracoes.Servico)
            {
                case Servico.NFSeGerarNfse:
                    cnpjPrestador = ConteudoXML.SelectSingleNode("//*[local-name()='prest']/*[local-name()='CNPJ']");
                    break;

                case Servico.NFSeConsultarNfse:
                    cnpjPrestador = ConteudoXML.SelectSingleNode("/*[local-name()='NFSe']/*[local-name()='CNPJ']");
                    break;

                default:
                    return null;
            }

            return cnpjPrestador?.InnerText;
        }

        private string GetXMLElementInnertext(string tag) => ConteudoXML.GetElementsByTagName(tag)[0]?.InnerText;

        private string GetXmlElementOuterXml(string tag) => ConteudoXML.GetElementsByTagName(tag)[0]?.OuterXml;

        /// <summary>
        /// Conteúdo do XML assinado.
        /// </summary>
        public override XmlDocument ConteudoXMLAssinado
        {
            get
            {
                if (Configuracoes.EncriptaTagAssinatura)
                {
                    XMLUtility.EncryptTagAssinaturaNFSe(Configuracoes.PadraoNFSe, ConteudoXML, Configuracoes.CertificadoDigital);
                }

                return ConteudoXML;
            }
        }

        /// <summary>
        /// Validar o XML
        /// </summary>
        protected override void XmlValidar()
        {
            RestaurarRotaConsultaNacional();
            ValidarRotaEventoNacional102();
            XmlValidarConteudo(); // Efetuar a validação antes de validar schema para evitar alguns erros que não ficam claros para o desenvolvedor.

            EncriptarTagAssinaturaPaulistanaAntesDaAssinaturaXML();

            var resultado = ValidarXMLCentralizadoNFSe();

            if (resultado.ValidacaoExecutada)
            {
                if (!resultado.Resultado.Validado)
                {
                    throw new ValidarXMLException(resultado.Resultado.MensagemRetorno);
                }

                return;
            }
        }

        private void RestaurarRotaConsultaNacional()
        {
            if (!consultaNacional.HasValue)
            {
                return;
            }

            var consulta = consultaNacional.Value;
            if (!Configuracoes.Definida || Configuracoes.ConsultaNacionalPreparada != consulta.Identificador ||
                Configuracoes.Servico != consulta.Operacao ||
                !Configuracoes.RotaNacionalCarregada(consulta.Nome, consulta.Versao))
            {
                Configuracoes.Servico = consulta.Operacao;
                Configuracoes.SchemaVersao = consulta.Versao;
                Configuracoes.Definida = false;
                DefinirConfiguracao();
            }
        }

        private void ValidarRotaEventoNacional102()
        {
            var raiz = ConteudoXML?.DocumentElement;
            if (Configuracoes.PadraoNFSe != PadraoNFSe.NACIONAL ||
                (!(this is CancelarNfse) && !(this is RecepcionarEvento) && raiz?.LocalName != "pedRegEvento") ||
                Configuracoes.ObterVersaoConsultaOuEventoNacional(nameof(CancelarNfse), ConteudoXML) != "1.02")
            {
                return;
            }

            var operacao = ObterNomeTagServico();
            if (!Configuracoes.EhEnvioEventoNacional(operacao))
            {
                return;
            }

            var ambienteXml = raiz["infPedReg", NfseNs.Ns]?["tpAmb", NfseNs.Ns]?.InnerText.Trim();
            var ambiente = XmlConvert.ToString((int)Configuracoes.TipoAmbiente);
            if (raiz.LocalName != "pedRegEvento" || raiz.NamespaceURI != NfseNs.Ns || ambienteXml != ambiente)
            {
                Configuracoes.RequestURI = string.Empty;
                throw new ValidarXMLException($"O pedido de evento da NFS-e Nacional 1.02 deve conter pedRegEvento/infPedReg/tpAmb correspondente ao ambiente configurado ({ambiente}).");
            }

            if (!Configuracoes.RotaNacionalCarregada(operacao, "1.02"))
            {
                Configuracoes.Definida = false;
                DefinirConfiguracao();
            }

            NACIONAL(operacao);
        }

        private void EncriptarTagAssinaturaPaulistanaAntesDaAssinaturaXML()
        {
            if (Configuracoes.EncriptaTagAssinatura &&
                Configuracoes.PadraoNFSe == PadraoNFSe.PAULISTANA)
            {
                XMLUtility.EncryptTagAssinaturaNFSe(Configuracoes.PadraoNFSe, ConteudoXML, Configuracoes.CertificadoDigital);
            }
        }

        private ResultadoValidacaoNFSe ValidarXMLCentralizadoNFSe()
        {
            var validator = new ValidarEstruturaXML();
            var tipoDFe = Configuracoes.TipoDFe;
            var urlChaveHomologacao = Configuracoes.UrlChaveHomologacao;
            var urlChaveProducao = Configuracoes.UrlChaveProducao;
            var urlQrCodeHomologacao = Configuracoes.UrlQrCodeHomologacao;
            var urlQrCodeProducao = Configuracoes.UrlQrCodeProducao;
            var resultado = validator.ValidarServico(ConteudoXML, Configuracoes);

            return new ResultadoValidacaoNFSe
            {
                ValidacaoExecutada = true,
                Resultado = resultado
            };
        }

        private class ResultadoValidacaoNFSe
        {
            public bool ValidacaoExecutada { get; set; }

            public ValidarEstruturaXML.ResultadoValidacao Resultado { get; set; }
        }

        /// <summary>
        /// Inicializa configurações, parâmetros e propriedades para execução do serviço.
        /// </summary>
        /// <param name="conteudoXML">Conteúdo do XML a ser enviado para o web-service</param>
        /// <param name="configuracao">Configurações a serem utilizadas para conexão e envio do XML para o web-service</param>
#if INTEROP
        [ComVisible(false)]
#endif
        protected override void Inicializar(XmlDocument conteudoXML, Configuracao configuracao)
        {
            Configuracoes = configuracao ?? throw new ArgumentNullException(nameof(configuracao));
            ConteudoXML = conteudoXML ?? throw new ArgumentNullException(nameof(conteudoXML));
            consultaNacional = null;

            if (Configuracoes.Definida && Configuracoes.PadraoNFSe == PadraoNFSe.NACIONAL)
            {
                var nomeServico = ConteudoXML.DocumentElement?.LocalName == "pedRegEvento"
                    ? nameof(CancelarNfse)
                    : GetType().Name;
                var versao = Configuracoes.ObterVersaoConsultaOuEventoNacional(nomeServico, ConteudoXML);
                if (Configuracoes.ConsultaNacionalPreparada != null ||
                    (versao != null && (versao == "1.02" || Configuracoes.SchemaVersao == "1.02")))
                {
                    Configuracoes.Definida = false;
                }
            }

            if (!Configuracoes.Definida)
            {
                DefinirConfiguracao();
            }

            ValidarConfiguracaoSIGCORP();
            System.Diagnostics.Trace.WriteLine(ConteudoXML?.InnerXml, "Unimake.DFe");

            XmlValidar();
        }

        /// <summary>
        /// Validar, o conteúdo das tags do XML, alguns validações manuais que o schema não faz. Vamos implementando novas regras na medida da necessidade de cada serviço.
        /// </summary>
        protected override void XmlValidarConteudo()
        {
            var raiz = ConteudoXML?.DocumentElement;
            if (Configuracoes.PadraoNFSe != PadraoNFSe.NACIONAL ||
                raiz?.NamespaceURI != Xml.NFSe.NACIONAL.Nfse.Ns ||
                (raiz.LocalName != "DPS" && raiz.LocalName != "NFSe"))
            {
                return;
            }

            var versao = string.IsNullOrWhiteSpace(Configuracoes.SchemaVersao)
                ? ValidarEstruturaXML.DefinirVersaoNFSe(ConteudoXML, Configuracoes.PadraoNFSe, Configuracoes.CodigoMunicipio)
                : Configuracoes.SchemaVersao;
            if (versao == "1.01")
            {
                new Validator.NFSe.NFSeNacionalComercioExteriorValidator { Xml = ConteudoXML.OuterXml }.Validate();
            }
        }

        /// <summary>
        /// Cria o conteúdo HTTP padrão para os serviços NFSe que consomem API.
        /// </summary>
        /// <returns>Conteúdo HTTP pronto para envio.</returns>
        protected override HttpContent CriarHttpContentPadrao()
        {
            if (Configuracoes.PadraoNFSe == PadraoNFSe.HM2SOLUCOES)
            {
                return new NfsePayloadBuilder().BuildHm2SolucoesContent(ConteudoXML);
            }

            if (Configuracoes.PadraoNFSe == PadraoNFSe.IPM && Configuracoes.SchemaVersao == "2.80")
            {
                return new NfsePayloadBuilder().BuildIpm280Content(Configuracoes, ConteudoXML);
            }

            return base.CriarHttpContentPadrao();
        }

#if INTEROP

        /// <summary>
        /// Executa o serviço: Assina o XML, valida e envia para o web-service
        /// </summary>
        /// <param name="conteudoXML">Conteúdo do XML que será enviado para o WebService</param>
        /// <param name="configuracao">Objeto "Configuracoes" com as propriedade necessária para a execução do serviço</param>
        [ComVisible(true)]
        public virtual void Executar(string conteudoXML, Configuracao configuracao)
        {
            try
            {
                if (configuracao is null)
                {
                    throw new ArgumentNullException(nameof(configuracao));
                }

                var xmlDoc = new XmlDocument();
                xmlDoc.LoadXml(conteudoXML);

                Inicializar(xmlDoc, configuracao);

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
        /// Executa o serviço: Assina o XML, valida e envia para o webservice
        /// </summary>
#if INTEROP
        [ComVisible(false)]
#endif
        public override void Executar()
        {
            XmlValidar();
            AjustarXMLAposAssinado();
            AtualizarHttpContentAposValidacao();

            base.Executar();
        }

        /// <summary>
        /// Atualiza o conteúdo HTTP de APIs NFSe depois que o XML foi assinado e validado.
        /// </summary>
        protected virtual void AtualizarHttpContentAposValidacao()
        {
            if (!Configuracoes.IsAPI || string.Equals(Configuracoes.MetodoAPI, "get", StringComparison.OrdinalIgnoreCase))
            {
                return;
            }

            if (Configuracoes.HttpContent != null)
            {
                Configuracoes.HttpContent.Dispose();
            }

            Configuracoes.HttpContent = CriarHttpContentPadrao();
        }


        /// <summary>
        /// Gravar o XML de distribuição em uma pasta no HD
        /// </summary>
        /// <param name="pasta">Pasta onde deve ser gravado o XML no HD</param>
        /// <param name="nomeArquivo">Nome do arquivo a ser gravado no HD</param>
        /// <param name="conteudoXML">String contendo o conteúdo do XML a ser gravado no HD</param>
#if INTEROP
        [ComVisible(true)]
#endif
        public override void GravarXmlDistribuicao(string pasta, string nomeArquivo, string conteudoXML)
        {
            //Como é o DEV que vai passar o XML por parâmetro, vou deixar ele gravar o que desejar. Wandrey 06/08/2026
            //if (Configuracoes.PadraoNFSe != PadraoNFSe.NACIONAL && Configuracoes.PadraoNFSe != PadraoNFSe.ELOTECH)
            //{
            //    throw new InvalidOperationException(
            //        $"O método GravarXmlDistribuicao(string pasta, string nomeArquivo, string conteudoXML) está disponível apenas para os padrões NACIONAL e ELOTECH. " +
            //        $"Padrão atual: {Configuracoes.PadraoNFSe}"
            //    );
            //}

            using (var fileStream = new FileStream(Path.Combine(pasta, nomeArquivo), FileMode.Create, FileAccess.Write, FileShare.Read))
            {
                GravarXmlDistribuicao(fileStream, conteudoXML, Encoding.UTF8);
            }
        }

        /// <summary>
        /// Gravar o XML de distribuição em um stream
        /// </summary>
        /// <param name="value">Conteúdo a ser gravado no stream</param>
        /// <param name="stream">Stream que vai receber o conteúdo do XML</param>
        /// <param name="encoding">Define o encodingo do stream, caso não informado ,será usado o UTF8</param>
#if INTEROP
        [ComVisible(false)]
#endif
        public virtual void GravarXmlDistribuicao(Stream stream,
                                                  string value,
                                                  Encoding encoding = null)
        {
            if (stream is null)
            {
                throw new ArgumentNullException(nameof(stream));
            }

            if (string.IsNullOrEmpty(value))
            {
                throw new ArgumentNullException(nameof(value));
            }

            if (encoding == null)
            {
                encoding = Encoding.UTF8;
            }

            var byteData = encoding.GetBytes(value);
            stream.Write(byteData, 0, byteData.Length);
            stream.Close();
        }

        #region Propriedades de Retorno - Padrão NACIONAL

        /// <summary>
        /// Valida se o padrão é NACIONAL antes de acessar propriedades específicas.
        /// </summary>
        private void ValidarPadraoNacional()
        {
            if (Configuracoes.PadraoNFSe != PadraoNFSe.NACIONAL)
            {
                throw new InvalidOperationException(
                    $"As propriedades Result e ResultErro estão disponíveis apenas para o padrão NACIONAL. " +
                    $"Padrão atual: {Configuracoes.PadraoNFSe}"
                );
            }
        }

        /// <summary>
        /// Criar retorno de erro do padrão NACIONAL.
        /// </summary>
        private Xml.NFSe.NACIONAL.Temp CriarResultErro(Xml.NFSe.NACIONAL.Temp retorno,
                                                       string codigo,
                                                       string descricao) =>
            new Xml.NFSe.NACIONAL.Temp
            {
                TipoAmbiente = retorno?.TipoAmbiente ?? Configuracoes.TipoAmbiente,
                VersaoAplicativo = retorno?.VersaoAplicativo,
                DataHoraProcessamento = retorno?.DataHoraProcessamento ?? default,
                Erro = CriarErroNacional(codigo, descricao)
            };

        /// <summary>
        /// Criar erro do padrão NACIONAL.
        /// </summary>
        private static Xml.NFSe.NACIONAL.Erro CriarErroNacional(string codigo,
                                                                string descricao,
                                                                string complemento = null) =>
            new Xml.NFSe.NACIONAL.Erro
            {
                Codigo = codigo,
                Descricao = descricao,
                Complemento = complemento
            };

        /// <summary>
        /// Normalizar o grupo "erros" para a propriedade "Erro" usada por C# e INTEROP/COM.
        /// </summary>
        private static void NormalizarErroNacional(Xml.NFSe.NACIONAL.Temp retorno)
        {
            if (retorno?.Erro != null || retorno?.Erros == null)
            {
                return;
            }

            retorno.Erro = CriarErroNacional(retorno.Erros.Codigo,
                                             retorno.Erros.Descricao,
                                             retorno.Erros.Complemento);
        }

        /// <summary>
        /// Resultado quando ocorreu erro (apenas para padrão NACIONAL).
        /// Retorna null se processamento foi bem-sucedido.
        /// </summary>
#if INTEROP
        [ComVisible(true)]
#endif
        public Xml.NFSe.NACIONAL.Temp ResultErro
        {
            get
            {
                ValidarPadraoNacional();

                if (string.IsNullOrWhiteSpace(RetornoWSString))
                {
                    return CriarResultErro(null, "0", "Não há retorno do servidor para processar.");
                }

                try
                {
                    var retorno = XMLUtility.Deserializar<Xml.NFSe.NACIONAL.Temp>(RetornoWSXML);
                    NormalizarErroNacional(retorno);

                    if (retorno?.Erro != null)
                    {
                        return retorno;
                    }

                    return CriarResultErro(retorno, "0", "O retorno do servidor não contém o evento processado nem os detalhes do erro.");
                }
                catch
                {
                    return CriarResultErro(null, "0", "Ocorreu uma falha ao tentar criar o objeto a partir do XML retornado da SEFAZ.");
                }
            }
        }

        #endregion
    }
}
