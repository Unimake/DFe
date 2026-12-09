using System;
using System.IO;
using System.Security.Cryptography;
using System.Security.Cryptography.X509Certificates;
using System.Threading.Tasks;
using System.Xml;
using System.Xml.Linq;
using Newtonsoft.Json;
using Newtonsoft.Json.Linq;
using Unimake.Business.DFe;
using Unimake.Business.DFe.ConsumirServico.Builders;
using Unimake.Business.DFe.ConsumirServico.Parsers;
using Unimake.Business.DFe.Servicos;
using Unimake.Business.DFe.Servicos.NFSe;
using Unimake.Business.DFe.Utility;
using Unimake.Business.DFe.Xml.NFSe.NACIONAL;
using Unimake.Exceptions;
using Xunit;
using ServicoNFSe = Unimake.Business.DFe.Servicos.NFSe.ServicoBase;

namespace Unimake.DFe.Test.NFSe.Servicos
{
    [Trait("DFe", "NFSe")]
    public class EventosNacionais102OfflineTest
    {
        private const string BaseProducao = "https://sefin.nfse.gov.br/v2";
        private const string BaseHomologacao = "https://sefin.producaorestrita.nfse.gov.br/SefinNacional";
        private const string Chave = "410690221234567800019500000000000001261000001A1Z20";
        private const string Cancelamento = "CancelarNfseEnvio-ped-cannfse.xml";
        private const string Confirmacao = "EventoConfirmacaoTomador-ped-regev.xml";

        [Theory]
        [InlineData(TipoAmbiente.Producao, BaseProducao)]
        [InlineData(TipoAmbiente.Homologacao, BaseHomologacao)]
        public async Task DeveReaproveitarConfiguracaoParaRegistrarEventos102(TipoAmbiente ambiente, string urlBase)
        {
            using var chaveCertificado = RSA.Create(2048);
            var pedido = new CertificateRequest("CN=Evento NFSe offline", chaveCertificado, HashAlgorithmName.SHA256, RSASignaturePadding.Pkcs1);
            var agora = DateTimeOffset.UtcNow;
            using var certificado = pedido.CreateSelfSigned(agora.AddDays(-1), agora.AddDays(1));
            var configuracao = Configurar(ambiente, Servico.NFSeCancelarNfse);
            configuracao.CertificadoDigital = certificado;
            var xml = LerXml(Cancelamento, ambiente);
            using var cancelar = new CancelarNfse(xml, configuracao);
            await VerificarPedido(cancelar, urlBase, Chave);

            var novaChave = Chave.Replace("A1Z2", "B2Y3", StringComparison.Ordinal);
            var confirmacao = LerXml(Confirmacao, ambiente);
            var dados = confirmacao.DocumentElement["infPedReg", NfseNs.Ns];
            dados.SetAttribute("Id", "PRE" + novaChave + "203202");
            dados["chNFSe", NfseNs.Ns].InnerText = novaChave;
            configuracao.Servico = Servico.NFSeRecepcionarEventosDiversos;
            using var recepcionar = new RecepcionarEvento(confirmacao, configuracao);
            await VerificarPedido(recepcionar, urlBase, novaChave);
        }

        [Theory]
        [InlineData(false)]
        [InlineData(true)]
        public void DeveRejeitarPedido102DeOutroAmbienteAntesDeAssinar(bool classeDerivada)
        {
            var xml = LerXml(Cancelamento, TipoAmbiente.Homologacao);
            var configuracao = Configurar(TipoAmbiente.Producao, Servico.NFSeCancelarNfse);
            var erro = Assert.Throws<ValidarXMLException>(() => classeDerivada
                ? new CancelamentoEspecializado(xml, configuracao)
                : new CancelarNfse(xml, configuracao));
            Assert.Contains("tpAmb", erro.Message);
            Assert.Empty(configuracao.RequestURI);
            Assert.Empty(xml.GetElementsByTagName("Signature", "http://www.w3.org/2000/09/xmldsig#"));
        }

        [Fact]
        public void DeveRecarregarRota101AoReutilizarConfiguracaoDeCancelamentoDerivado102()
        {
            using var rsa = RSA.Create(2048);
            var pedido = new CertificateRequest("CN=Cancelamento NFSe offline", rsa, HashAlgorithmName.SHA256, RSASignaturePadding.Pkcs1);
            var agora = DateTimeOffset.UtcNow;
            using var certificado = pedido.CreateSelfSigned(agora.AddDays(-1), agora.AddDays(1));
            var configuracao = Configurar(TipoAmbiente.Producao, Servico.NFSeCancelarNfse);
            configuracao.CertificadoDigital = certificado;
            using var atual = new CancelamentoEspecializado(LerXml(Cancelamento, TipoAmbiente.Producao), configuracao);
            Assert.Equal($"{BaseProducao}/nfse/{Chave}/eventos", configuracao.RequestURI);

            var xmlLegado = LerXml(Cancelamento, TipoAmbiente.Producao);
            xmlLegado.DocumentElement.SetAttribute("versao", "1.01");
            using var legado = new CancelamentoEspecializado(xmlLegado, configuracao);

            Assert.StartsWith("https://sefin.nfse.gov.br/sefinnacional/nfse/", configuracao.RequestURI);
            Assert.EndsWith("/eventos", configuracao.RequestURI);
        }

        [Theory]
        [InlineData("101101", "001", false, true)]
        [InlineData("101101", "1", false, true)]
        [InlineData("101101", "001", true, false)]
        [InlineData("203202", "001", false, false)]
        [InlineData("101101", "002", false, false)]
        [InlineData("101101", null, false, false)]
        public void DeveConferirIdentidadeNoRetornoDaConsultaDeEvento102(string tipo, string sequencial, bool outraChave, bool valido)
        {
            var xmlConsulta = LerXml("ConsultarEventosNfse-ped-consevennfse.xml", TipoAmbiente.Homologacao);
            var chaveConsultada = xmlConsulta.DocumentElement["infConsPedRegEvento", NfseNs.Ns]["chNFSe", NfseNs.Ns].InnerText;
            using var consulta = new ConsultarEvento(xmlConsulta,
                Configurar(TipoAmbiente.Homologacao, Servico.NFSeConsultarEventosDiversos));
            var pedido = XElement.Parse(LerXml(tipo == "101101" ? Cancelamento : Confirmacao, TipoAmbiente.Homologacao).DocumentElement.OuterXml);
            XNamespace ns = NfseNs.Ns;
            pedido.Element(ns + "infPedReg").Element(ns + "chNFSe").Value = outraChave ? Chave : chaveConsultada;
            var evento = new XElement(ns + "evento", new XAttribute("versao", "1.02"),
                new XElement(ns + "infEvento",
                    sequencial == null ? null : new XElement(ns + "nSeqEvento", sequencial),
                    new XElement(ns + "nDFSe", "1234567890123"),
                    pedido));
            var xmlEvento = new XmlDocument();
            xmlEvento.LoadXml(evento.ToString(SaveOptions.DisableFormatting));
            AtribuirRetorno(consulta, new
            {
                tipoAmbiente = 2,
                versaoAplicativo = "Teste",
                dataHoraProcessamento = "2026-12-09T09:30:00-03:00",
                eventoXmlGZipB64 = Compress.GZIPCompress(xmlEvento)
            });

            consulta.ProcessarRetorno();

            Assert.Equal(2, consulta.Result.TipoAmbiente);
            Assert.Equal("Teste", consulta.Result.VersaoAplicativo);
            Assert.Equal("2026-12-09T09:30:00-03:00", consulta.Result.DataHoraProcessamento);
            if (!valido)
            {
                Assert.Null(consulta.Result.Eventos);
                Assert.Equal("RETORNO_INVALIDO", consulta.Result.Erro.Codigo);
                return;
            }

            Assert.Null(consulta.Result.Erro);
            Assert.Equal(chaveConsultada, consulta.Result.Eventos.ChaveAcesso);
            Assert.Equal("101101", consulta.Result.Eventos.TipoEvento);
            Assert.Equal("1234567890123", consulta.Result.Eventos.ArquivoXml.Evento.InfEvento.NDFSe);
            Assert.Contains("<arquivoXml>", consulta.RetornoWSString);
        }

        [Theory]
        [InlineData("1.01")]
        [InlineData("1.02")]
        public void DevePreservarRetornoLegadoDaConsultaDeEvento(string versao)
        {
            var configuracao = Configurar(TipoAmbiente.Homologacao, Servico.NFSeConsultarEventosDiversos);
            configuracao.PadraoNFSe = PadraoNFSe.NACIONAL;
            configuracao.SchemaVersao = versao;
            configuracao.WebTagRetorno = "prop:innertext";
            using var consulta = new ConsultarEvento { Configuracoes = configuracao };
            var xmlEvento = new XmlDocument();
            xmlEvento.LoadXml($"<evento xmlns=\"{NfseNs.Ns}\" versao=\"1.01\"/>");
            var compactado = Compress.GZIPCompress(xmlEvento);
            AtribuirRetorno(consulta, new
            {
                eventos = new { arquivoXml = Convert.ToBase64String(System.Text.Encoding.ASCII.GetBytes(compactado)) }
            });

            consulta.ProcessarRetorno();

            Assert.Equal("1.01", consulta.Result.Eventos.ArquivoXml.Evento.Versao);
        }

        private static async Task VerificarPedido(ServicoNFSe servico, string urlBase, string chave)
        {
            var configuracao = servico.Configuracoes;
            Assert.Equal("1.02", configuracao.SchemaVersao);
            Assert.Equal($"{urlBase}/nfse/{chave}/eventos", configuracao.RequestURI);
            Assert.Equal("post", configuracao.MetodoAPI);
            Assert.Equal("eventoXmlGZipB64", configuracao.WebTagRetorno);
            var assinado = servico.ConteudoXMLAssinado;
            Assert.NotNull(assinado.DocumentElement["Signature", "http://www.w3.org/2000/09/xmldsig#"]);
            using var conteudo = new CommonApiPayloadBuilder().Build(configuracao, assinado);
            var json = JObject.Parse(await conteudo.ReadAsStringAsync());
            Assert.Equal(assinado.OuterXml, Compress.GZIPDecompress(json.Value<string>("pedidoRegistroEventoXmlGZipB64")));
        }

        private static void AtribuirRetorno(ConsultarEvento consulta, object json)
        {
            var api = new APIConfig { TagRetorno = consulta.Configuracoes.WebTagRetorno };
            var retorno = new ApiJsonXmlExtractor().ExtractXml(ref api, JsonConvert.SerializeObject(json));
            consulta.RetornoWSXML = new XmlDocument();
            consulta.RetornoWSXML.LoadXml(retorno);
            consulta.RetornoWSString = retorno;
        }

        private static Configuracao Configurar(TipoAmbiente ambiente, Servico servico) => new Configuracao
        {
            TipoDFe = TipoDFe.NFSe,
            CodigoMunicipio = 1001058,
            TipoAmbiente = ambiente,
            Servico = servico,
            SchemaVersao = "1.01"
        };

        private static XmlDocument LerXml(string arquivo, TipoAmbiente ambiente)
        {
            var xml = new XmlDocument();
            xml.Load(Path.Combine(@"..\..\..\NFSe\Resources\NACIONAL\1.02", arquivo));
            var infPedReg = xml.DocumentElement["infPedReg", NfseNs.Ns];
            if (infPedReg != null)
            {
                infPedReg["tpAmb", NfseNs.Ns].InnerText = XmlConvert.ToString((int)ambiente);
            }

            return xml;
        }

        private sealed class CancelamentoEspecializado : CancelarNfse
        {
            public CancelamentoEspecializado(XmlDocument xml, Configuracao configuracao) : base(xml, configuracao) { }

            protected override string ObterNomeTagServico() => nameof(CancelarNfse);
        }
    }
}
