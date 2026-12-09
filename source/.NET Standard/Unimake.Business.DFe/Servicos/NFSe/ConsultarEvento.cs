using System;
using System.Globalization;
using System.Text;

#if INTEROP
using System.Runtime.InteropServices;
#endif
using System.Xml;
using Unimake.Business.DFe.Xml.NFSe.NACIONAL;
using Unimake.Business.DFe.Utility;

namespace Unimake.Business.DFe.Servicos.NFSe
{
    /// <summary>
    /// Enviar o XML de Consulta de Eventos da NFSe para o webservice
    /// </summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Servicos.NFSe.ConsultarEvento")]
    [ComVisible(true)]
#endif
    public class ConsultarEvento : ServicoBase
    {
        /// <summary>
        /// Construtor
        /// </summary>
        public ConsultarEvento() : base() { }

        /// <summary>
        /// Construtor
        /// </summary>
        /// <param name="conteudoXML">Conteúdo do XML que será enviado para o WebService</param>
        /// <param name="configuracao">Objeto "Configuracoes" com as propriedade necessária para a execução do serviço</param>
        public ConsultarEvento(string conteudoXML, Configuracao configuracao) : this()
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
        public ConsultarEvento(XmlDocument conteudoXML, Configuracao configuracao) : this()
            => Inicializar(conteudoXML, configuracao);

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

        /// <summary>
        /// Resultado da consulta de eventos (sucesso ou erro)
        /// </summary>
#if INTEROP
        [ComVisible(true)]
#endif
        public RetConsPedRegEvento Result
        {
            get
            {
                if (string.IsNullOrWhiteSpace(RetornoWSString))
                    return null;

                try
                {
                    return XMLUtility.Deserializar<RetConsPedRegEvento>(RetornoWSXML);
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
        [ComVisible(true)]
        public override void Executar(string conteudoXML, Configuracao configuracao)
            => base.Executar(conteudoXML, configuracao);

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

            ProcessarRetorno();
        }

        /// <summary>
        /// Processa o retorno do webservice.
        /// Converte o XML compactado no contrato da consulta e trata erros HTTP em JSON.
        /// </summary>
        internal void ProcessarRetorno()
        {
            if (string.IsNullOrWhiteSpace(RetornoWSString) || RetornoWSXML == null)
                return;

            try
            {
                if (TratarErroJson())
                    return;

                var raiz = RetornoWSXML.DocumentElement;
                var eventoCompactado = raiz?["eventoXmlGZipB64", string.Empty];
                if (Configuracoes.PadraoNFSe == PadraoNFSe.NACIONAL && Configuracoes.SchemaVersao == "1.02" &&
                    raiz?.Name == "temp" && raiz.NamespaceURI.Length == 0 && eventoCompactado != null)
                {
                    NormalizarRetornoNacional102(raiz, eventoCompactado);
                    return;
                }

                var arquivoXmlNode = RetornoWSXML.GetElementsByTagName("arquivoXml");
                if (arquivoXmlNode?.Count == 0)
                    return;

                var base64Content = arquivoXmlNode[0]?.InnerText;
                if (string.IsNullOrEmpty(base64Content))
                    return;

                var xmlDescomprimido = DescomprimirBase64Duplo(base64Content);

                var arquivoXmlElement = (XmlElement)arquivoXmlNode[0];
                arquivoXmlElement.InnerXml = "";

                var xmlDocEvento = new XmlDocument();
                xmlDocEvento.LoadXml(xmlDescomprimido);

                var eventoImportado = RetornoWSXML.ImportNode(xmlDocEvento.DocumentElement, true);
                arquivoXmlElement.AppendChild(eventoImportado);

                RetornoWSString = RetornoWSXML.OuterXml;
            }
            catch
            {
                // Mantém retorno original
            }
        }

        private void NormalizarRetornoNacional102(XmlElement raiz, XmlElement eventoCompactado)
        {
            var xmlEvento = new XmlDocument { PreserveWhitespace = true };
            xmlEvento.LoadXml(Compress.GZIPDecompress(eventoCompactado.InnerText));
            var evento = xmlEvento.DocumentElement;
            var consulta = ConteudoXML?.DocumentElement?["infConsPedRegEvento", NfseNs.Ns];
            var info = evento?["infEvento", NfseNs.Ns];
            var pedido = info?["pedRegEvento", NfseNs.Ns]?["infPedReg", NfseNs.Ns];
            var chave = consulta?["chNFSe", NfseNs.Ns]?.InnerText.Trim();
            var tipo = consulta?["tipoEvento", NfseNs.Ns]?.InnerText.Trim();
            var sequencial = consulta?["numSeqEvento", NfseNs.Ns]?.InnerText.Trim();
            if (evento?.LocalName != "evento" || evento.NamespaceURI != NfseNs.Ns ||
                string.IsNullOrEmpty(chave) || chave != pedido?["chNFSe", NfseNs.Ns]?.InnerText.Trim() ||
                string.IsNullOrEmpty(tipo) || pedido?["e" + tipo, NfseNs.Ns] == null ||
                !int.TryParse(sequencial, NumberStyles.None, CultureInfo.InvariantCulture, out var numeroSolicitado) ||
                !int.TryParse(info?["nSeqEvento", NfseNs.Ns]?.InnerText.Trim(), NumberStyles.None, CultureInfo.InvariantCulture, out var numeroRecebido) ||
                numeroSolicitado != numeroRecebido)
            {
                var erro = RetornoWSXML.CreateElement("erro");
                erro.AppendChild(RetornoWSXML.CreateElement("codigo")).InnerText = "RETORNO_INVALIDO";
                erro.AppendChild(RetornoWSXML.CreateElement("descricao")).InnerText =
                    "O evento retornado pela NFS-e Nacional 1.02 não corresponde à chave, ao tipo ou ao sequencial consultado.";
                raiz.ReplaceChild(erro, eventoCompactado);
                RetornoWSString = RetornoWSXML.OuterXml;
                return;
            }

            var eventos = RetornoWSXML.CreateElement("eventos");
            eventos.AppendChild(RetornoWSXML.CreateElement("chaveAcesso")).InnerText = chave;
            eventos.AppendChild(RetornoWSXML.CreateElement("tipoEvento")).InnerText = tipo;

            var arquivo = eventos.AppendChild(RetornoWSXML.CreateElement("arquivoXml"));
            arquivo.AppendChild(RetornoWSXML.ImportNode(evento, true));
            raiz.ReplaceChild(eventos, eventoCompactado);
            RetornoWSString = RetornoWSXML.OuterXml;
        }

        /// <summary>
        /// Descomprime Base64 duplo + GZIP
        /// </summary>
        private string DescomprimirBase64Duplo(string base64Content)
        {
            var primeiroNivel = Convert.FromBase64String(base64Content);

            var asciiText = Encoding.ASCII.GetString(primeiroNivel);
            var bytes = Convert.FromBase64String(asciiText.Trim());

            return Compress.GZIPDecompress(Convert.ToBase64String(bytes));
        }

        /// <summary>
        /// Trata erros HTTP que retornam JSON
        /// </summary>
        private bool TratarErroJson()
        {
            try
            {
                var stringNode = RetornoWSXML.GetElementsByTagName("string");
                if (stringNode?.Count == 0)
                    return false;

                var conteudo = stringNode[0]?.InnerText;
                if (string.IsNullOrEmpty(conteudo) || !conteudo.Contains("{"))
                    return false;

                var indexJson = conteudo.IndexOf('{');
                var mensagemErro = conteudo.Substring(0, indexJson).Trim();
                var jsonParte = conteudo.Substring(indexJson);

                var xmlTemp = Newtonsoft.Json.JsonConvert.DeserializeXmlNode(jsonParte, "temp");

                var erroNode = xmlTemp.CreateElement("erro");

                var codigoNode = xmlTemp.CreateElement("codigo");
                codigoNode.InnerText = ((int)HttpStatusCode).ToString();
                erroNode.AppendChild(codigoNode);

                var descNode = xmlTemp.CreateElement("descricao");
                descNode.InnerText = mensagemErro;
                erroNode.AppendChild(descNode);

                xmlTemp.DocumentElement.AppendChild(erroNode);

                RetornoWSString = xmlTemp.OuterXml;
                RetornoWSXML = xmlTemp;

                return true;
            }
            catch
            {
                return false;
            }
        }
    }
}

