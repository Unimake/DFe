#if INTEROP
using System.Runtime.InteropServices;
#endif

using System;
using System.IO;
using System.Xml;
using Unimake.Business.DFe.ConsumirServico.Compatibility;
using Unimake.Business.DFe.Servicos.Interop;
using Unimake.Business.DFe.Utility;
using Unimake.Business.DFe.Xml.NFeABI;
using Unimake.Exceptions;

namespace Unimake.Business.DFe.Servicos.NFeABI
{
    /// <summary>Envia um evento da NF-e ABI ao Ambiente Nacional.</summary>
#if INTEROP
    [ClassInterface(ClassInterfaceType.AutoDual)]
    [ProgId("Unimake.Business.DFe.Servicos.NFeABI.RecepcaoEvento")]
    [ComVisible(true)]
#endif
    public class RecepcaoEvento : ServicoBase, IInteropService<EventoNFeABI>
    {
        private const string NamespaceRecepcaoEvento = "http://www.portalfiscal.inf.br/nfeabi/wsdl/NFeABIRecepcaoEvento";
        private const string SoapActionRecepcaoEvento = NamespaceRecepcaoEvento + "/nfeabiRecepcaoEvento";
        private const string TagRetornoRecepcaoEvento = "nfeabiRecepcaoEventoResult";

        /// <summary>Cria o serviço para inicialização posterior.</summary>
        public RecepcaoEvento() { }

        /// <summary>Prepara o evento tipado para envio.</summary>
        /// <param name="evento">Evento da NF-e ABI.</param>
        /// <param name="configuracao">Configuração do serviço.</param>
        public RecepcaoEvento(EventoNFeABI evento, Configuracao configuracao) : this()
        {
            Inicializar(PrepararEvento(evento), configuracao);
        }

        /// <summary>Prepara um XML de evento para envio.</summary>
        /// <param name="conteudoXML">XML do evento.</param>
        /// <param name="configuracao">Configuração do serviço.</param>
        public RecepcaoEvento(string conteudoXML, Configuracao configuracao) : this()
        {
            var xml = new XmlDocument();
            xml.LoadXml(conteudoXML);
            Inicializar(xml, configuracao);
        }

        /// <summary>Evento preparado para envio, incluindo a assinatura.</summary>
        public EventoNFeABI EventoNFeABI => ConteudoXMLAssinado == null
            ? null
            : XMLUtility.Deserializar<EventoNFeABI>(ConteudoXMLAssinado);

        /// <summary>Retorno tipado do registro do evento.</summary>
        public RetEventoNFeABI Result
        {
            get
            {
                if (RetornoWSXML?.DocumentElement != null)
                {
                    return XMLUtility.Deserializar<RetEventoNFeABI>(CriarRetornoCompativel(RetornoWSXML.OuterXml));
                }

                return new RetEventoNFeABI
                {
                    InfEvento = new InfRetEventoNFeABI
                    {
                        CStat = 0,
                        XMotivo = "Ocorreu uma falha ao tentar criar o objeto a partir do XML retornado da SEFAZ."
                    }
                };
            }
        }

        /// <inheritdoc />
        protected override void DefinirConfiguracao()
        {
            var evento = XMLUtility.Deserializar<EventoNFeABI>(ConteudoXML);
            var informacoes = evento.InfEvento
                ?? throw new ValidarXMLException("O grupo obrigatório <infEvento> não foi localizado na NFeABI.");
            var codigoUF = (int)informacoes.COrgao;

            // O código 91 identifica o Ambiente Nacional no XML. O catálogo é carregado pela UF da chave.
            if (informacoes.COrgao == UFBrasil.AN)
            {
                var chave = informacoes.ChNFeABI;
                if (chave == null || chave.Length != 44 || !int.TryParse(chave.Substring(0, 2), out codigoUF))
                {
                    throw new ValidarXMLException("A chave da NFeABI não contém o código da UF necessário para a recepção do evento.");
                }
            }

            Configuracoes.Servico = Servico.NFeABIRecepcaoEvento;
            Configuracoes.CodigoUF = codigoUF;
            Configuracoes.TipoAmbiente = informacoes.TpAmb;
            Configuracoes.TipoEmissao = TipoEmissao.Normal;
            Configuracoes.Modelo = ModeloDFe.NFeABI;
            Configuracoes.SchemaVersao = evento.Versao;
            base.DefinirConfiguracao();
        }

        /// <inheritdoc />
        protected override void XmlValidarConteudo()
        {
            var evento = XMLUtility.Deserializar<EventoNFeABI>(ConteudoXML);
            evento.Validar();
            ValidarConfiguracaoEvento(evento.InfEvento.TpAmb);

            var namespaces = new XmlNamespaceManager(ConteudoXML.NameTable);
            namespaces.AddNamespace("abi", "http://www.portalfiscal.inf.br/nfeabi");
            var idInformado = ConteudoXML.SelectSingleNode("/abi:evento/abi:infEvento/@Id", namespaces)?.Value;
            if (!string.Equals(idInformado, evento.InfEvento.Id, StringComparison.Ordinal))
            {
                throw new ValidarXMLException("O atributo Id de <infEvento> deve corresponder a ID + tpEvento + chNFeABI + nSeqEvento com três dígitos.");
            }
        }

        private void ValidarConfiguracaoEvento(TipoAmbiente ambienteEvento)
        {
            if (ambienteEvento != Configuracoes.TipoAmbiente)
            {
                throw new ValidarXMLException($"O tpAmb de <infEvento> ({(int)ambienteEvento}) diverge do ambiente configurado para a recepção do evento ({(int)Configuracoes.TipoAmbiente}).");
            }

            if (Configuracoes.Servico != Servico.NFeABIRecepcaoEvento)
            {
                throw new ValidarXMLException($"A configuração da recepção de eventos da NFeABI exige o serviço {Servico.NFeABIRecepcaoEvento}. Serviço informado: {Configuracoes.Servico}.");
            }

            if (Configuracoes.IsAPI)
            {
                throw new ValidarXMLException("A recepção de eventos da NFeABI exige transporte SOAP. Remova as URLs dos campos RequestURIHomologacao e RequestURIProducao da configuração.");
            }

            var soapAction = ambienteEvento == TipoAmbiente.Producao
                ? Configuracoes.WebActionProducao
                : Configuracoes.WebActionHomologacao;
            if (!string.Equals(soapAction, SoapActionRecepcaoEvento, StringComparison.Ordinal))
            {
                throw new ValidarXMLException("A ação SOAP da configuração não corresponde à operação nfeabiRecepcaoEvento.");
            }

            ValidarEnvelopeSoap(Configuracoes.WebSoapString);

            var tagRetorno = ConfiguracaoWSSoapMapper.ObterTagRetorno(Configuracoes);
            if (!string.Equals(tagRetorno, TagRetornoRecepcaoEvento, StringComparison.Ordinal))
            {
                throw new ValidarXMLException($"A tag de retorno SOAP efetiva da recepção de eventos da NFeABI deve ser {TagRetornoRecepcaoEvento}.");
            }
        }

        private static void ValidarEnvelopeSoap(string template)
        {
            var envelope = new XmlDocument();
            try
            {
                using (var reader = XmlReader.Create(new StringReader(template ?? string.Empty)))
                {
                    envelope.Load(reader);
                }
            }
            catch (XmlException)
            {
                throw new ValidarXMLException("O envelope SOAP da configuração da recepção de eventos da NFeABI deve conter XML válido.");
            }

            var namespaces = new XmlNamespaceManager(envelope.NameTable);
            namespaces.AddNamespace("soap", "http://www.w3.org/2003/05/soap-envelope");
            namespaces.AddNamespace("evento", NamespaceRecepcaoEvento);
            if (envelope.SelectSingleNode("/soap:Envelope/soap:Body/*[1][self::evento:nfeabiDadosMsg]", namespaces) == null)
            {
                throw new ValidarXMLException("O envelope SOAP da configuração deve conter nfeabiDadosMsg no namespace da operação NFeABIRecepcaoEvento.");
            }
        }

        private static XmlDocument PrepararEvento(EventoNFeABI evento)
        {
            if (evento == null)
            {
                throw new ArgumentNullException(nameof(evento));
            }

            // O serializador pode omitir valores conflitantes, como o CPF quando o CNPJ também é informado.
            evento.Validar();
            return evento.GerarXML();
        }

        /// <inheritdoc />
#if INTEROP
        [ComVisible(false)]
#endif
        public override void Executar()
        {
            LimparRetornoWS();
            var evento = EventoNFeABI
                ?? throw new InvalidOperationException("Nenhum evento da NFeABI foi preparado para envio.");
            ValidarConfiguracaoEvento(evento.InfEvento.TpAmb);
            base.Executar();
        }

#if INTEROP
        /// <summary>Prepara o evento tipado e transmite ao autorizador.</summary>
        /// <param name="evento">Evento da NF-e ABI.</param>
        /// <param name="configuracao">Configuração do serviço.</param>
        [ComVisible(true)]
        public void Executar([MarshalAs(UnmanagedType.IUnknown)] EventoNFeABI evento, [MarshalAs(UnmanagedType.IUnknown)] Configuracao configuracao)
        {
            var preparado = false;
            try
            {
                LimparRetornoWS();
                LimparConteudoXML();
                Inicializar(PrepararEvento(evento), configuracao);
                preparado = true;
                Executar();
            }
            catch (Exception ex)
            {
                if (!preparado)
                {
                    LimparConteudoXML();
                }

                ThrowHelper.Instance.Throw(ex);
            }
        }
#endif
    }
}
