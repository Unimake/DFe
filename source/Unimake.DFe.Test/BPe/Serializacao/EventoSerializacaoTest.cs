using System;
using System.Globalization;
using System.IO;
using System.Linq;
using System.Xml;
using Unimake.Business.DFe;
using Unimake.Business.DFe.Servicos;
using Unimake.Business.DFe.Xml.BPe;
using Xunit;

namespace Unimake.DFe.Test.BPe.Serializacao
{
    public class EventoSerializacaoTest
    {
        private const string NS = "http://www.portalfiscal.inf.br/bpe";

        [Theory]
        [Trait("DFe", "BPe")]
        [InlineData(true)]
        [InlineData(false)]
        public void ConfirmacaoEmbarquePreservaDataComFusoETributacaoOpcional(bool comTributacao)
        {
            var original = new XmlDocument();
            original.Load(@"..\..\..\BPe\Resources\eventoBPe-110130-confirmacao-embarque.xml");
            var payloadOriginal = ObterDetalhamento(original, "evConfirmacaoEmbarque");
            if (!comTributacao)
            {
                payloadOriginal.RemoveChild(payloadOriginal["gIBSCBS", NS]);
                payloadOriginal["descEvento", NS].InnerText = "Confirmacao do Embarque";
            }

            var evento = new EventoBPe().LerXML<EventoBPe>(original);
            Assert.Equal(TipoEventoBPe.ConfirmacaoEmbarque, evento.InfEvento.TpEvento);
            Assert.StartsWith("ID110130", evento.InfEvento.Id);
            var detalhe = evento.InfEvento.DetEvento.EvConfirmacaoEmbarque;
            Assert.NotNull(detalhe);
            Assert.Equal(comTributacao ? DescricaoConfirmacaoEmbarqueBPe.ComAcentos : DescricaoConfirmacaoEmbarqueBPe.SemAcentos,
                detalhe.DescEvento);
            Assert.Equal("035260000000001", detalhe.NProt);
            var horarioEmbarque = new DateTime(2026, 7, 6, 17, 30, 0);
#if INTEROP
            Assert.Equal(new DateTimeOffset(horarioEmbarque, TimeSpan.FromHours(-4)).UtcDateTime, detalhe.DhEmbarque);
            Assert.Equal(DateTimeKind.Utc, detalhe.DhEmbarque.Kind);
#else
            Assert.Equal(horarioEmbarque, detalhe.DhEmbarque.DateTime);
            Assert.Equal(TimeSpan.FromHours(-4), detalhe.DhEmbarque.Offset);
#endif
            Assert.Equal("2026-07-06T17:30:00-04:00", detalhe.DhEmbarqueField);
            Assert.Equal(comTributacao, detalhe.GIBSCBS != null);
            if (comTributacao)
            {
                Assert.Equal(1.2345, detalhe.GIBSCBS.PIBSUF);
                Assert.Equal(0, detalhe.GIBSCBS.VIBSMun);
                Assert.Equal(103.58, detalhe.GIBSCBS.VTotDFe);
            }

            var xml = evento.GerarXML();
            var payload = ObterDetalhamento(xml, "evConfirmacaoEmbarque");
            Assert.Equal("110130", xml.DocumentElement["infEvento", NS]["tpEvento", NS].InnerText);
            Assert.Equal(payloadOriginal.InnerText, payload.InnerText);
            if (comTributacao)
            {
                Assert.Equal(new[] { "descEvento", "nProt", "dhEmbarque", "gIBSCBS" },
                    payload.ChildNodes.Cast<XmlElement>().Select(e => e.LocalName));
                Assert.Equal(new[] { "vBP", "vBC", "pIBSUF", "vIBSUF", "pIBSMun", "vIBSMun", "pCBS", "vCBS", "vTotDFe" },
                    payload["gIBSCBS", NS].ChildNodes.Cast<XmlElement>().Select(e => e.LocalName));
            }
            else
            {
                Assert.Equal(new[] { "descEvento", "nProt", "dhEmbarque" },
                    payload.ChildNodes.Cast<XmlElement>().Select(e => e.LocalName));
            }

            ValidarDetalhamento(detalhe.GerarXML(), "evConfirmacaoEmb");

            var utc = new DateTime(2026, 7, 6, 21, 30, 0, DateTimeKind.Utc);
#if INTEROP
            detalhe.DhEmbarque = utc;
#else
            detalhe.DhEmbarque = new DateTimeOffset(utc);
#endif
            Assert.Equal("2026-07-06T21:30:00+00:00", detalhe.GerarXML().DocumentElement["dhEmbarque", NS].InnerText);
        }

#if INTEROP
        [Theory]
        [Trait("DFe", "BPe")]
        [InlineData("2026-07-06T17:30:00-04:00")]
        [InlineData("2026-07-06T21:30:00+00:00")]
        public void CopiarDhEmbarquePelaPropriedadePreservaOInstante(string dataComFuso)
        {
            var original = new EvConfirmacaoEmbarque { DhEmbarqueField = dataComFuso };
            var copia = new EvConfirmacaoEmbarque { DhEmbarque = original.DhEmbarque };

            var dataSerializada = copia.GerarXML().DocumentElement["dhEmbarque", NS].InnerText;
            var instante = DateTimeOffset.Parse(dataSerializada, CultureInfo.InvariantCulture).UtcDateTime;
            Assert.Equal(new DateTime(2026, 7, 6, 21, 30, 0, DateTimeKind.Utc), instante);
            Assert.Equal(dataComFuso, original.DhEmbarqueField);
        }
#endif

        [Theory]
        [Trait("DFe", "BPe")]
        [InlineData(true)]
        [InlineData(false)]
        public void CancelamentoConfirmacaoEmbarquePreservaProtocolos(bool comAcentos)
        {
            var original = new XmlDocument();
            original.Load(@"..\..\..\BPe\Resources\eventoBPe-110131-cancelamento-confirmacao-embarque.xml");
            var payloadOriginal = ObterDetalhamento(original, "evCancConfirmacaoEmb");
            if (!comAcentos)
            {
                payloadOriginal["descEvento", NS].InnerText = "Cancelamento da Confirmacao do Embarque";
            }

            var evento = new EventoBPe().LerXML<EventoBPe>(original);
            Assert.Equal(TipoEventoBPe.CancelamentoConfirmacaoEmbarque, evento.InfEvento.TpEvento);
            Assert.StartsWith("ID110131", evento.InfEvento.Id);
            var detalhe = evento.InfEvento.DetEvento.EvCancConfirmacaoEmb;
            Assert.NotNull(detalhe);
            Assert.Equal(comAcentos ? DescricaoCancelamentoConfirmacaoEmbarqueBPe.ComAcentos : DescricaoCancelamentoConfirmacaoEmbarqueBPe.SemAcentos,
                detalhe.DescEvento);
            Assert.Equal("035260000000001", detalhe.NProt);
            Assert.Equal("035260000000002", detalhe.NProtConfirmacaoEmb);

            var xml = evento.GerarXML();
            var payload = ObterDetalhamento(xml, "evCancConfirmacaoEmb");
            Assert.Equal("110131", xml.DocumentElement["infEvento", NS]["tpEvento", NS].InnerText);
            Assert.Equal(payloadOriginal.InnerText, payload.InnerText);
            Assert.Equal(new[] { "descEvento", "nProt", "nProtConfirmacaoEmb" },
                payload.ChildNodes.Cast<XmlElement>().Select(e => e.LocalName));
            ValidarDetalhamento(detalhe.GerarXML(), "evCancConfirmacaoEmb");
        }

        private static XmlElement ObterDetalhamento(XmlDocument xml, string tag)
        {
            var detalhe = xml.DocumentElement["infEvento", NS]["detEvento", NS][tag, NS];
            Assert.NotNull(detalhe);
            return detalhe;
        }

        private static void ValidarDetalhamento(XmlDocument xml, string schema)
        {
            var validador = new ValidarSchema();
            validador.Validar(xml, "BPe." + schema + "_v1.00.xsd", NS);
            Assert.True(validador.Success, validador.ErrorMessage);
        }

        [Fact]
        [Trait("DFe", "BPe")]
        public void FornecimentoNaoRealizadoPreservaDetalheEValoresObrigatorios()
        {
            const string ns = "http://www.portalfiscal.inf.br/bpe";
            var original = new XmlDocument();
            original.Load(@"..\..\..\BPe\Resources\eventoBPe-112140-fornecimento-nao-realizado.xml");
            var evento = new EventoBPe().LerXML<EventoBPe>(original);

            Assert.Equal(TipoEventoBPe.FornecimentoNaoRealizado, evento.InfEvento.TpEvento);
            Assert.StartsWith("ID112140", evento.InfEvento.Id);
            var detalhe = evento.InfEvento.DetEvento.EvFornNaoRealizBPe;
            Assert.NotNull(detalhe);
            Assert.Equal("Fornecimento Não Realizado", detalhe.DescEvento);
            Assert.Equal("035260000000001", detalhe.NProt);
            Assert.Equal(0d, detalhe.VIBS);
            Assert.Equal(12.34d, detalhe.VCBS);

            var xml = evento.GerarXML();
            var infEvento = xml.DocumentElement["infEvento", ns];
            Assert.Equal("112140", infEvento["tpEvento", ns].InnerText);
            var payload = infEvento["detEvento", ns]["evFornNaoRealizBPe", ns];
            Assert.NotNull(payload);
            Assert.Equal(new[] { "descEvento", "nProt", "vIBS", "vCBS" },
                payload.ChildNodes.Cast<XmlElement>().Select(e => e.LocalName));
            Assert.Equal(original.GetElementsByTagName("evFornNaoRealizBPe", ns)[0].InnerText, payload.InnerText);
            Assert.Equal("0.00", payload["vIBS", ns].InnerText);
            Assert.Equal("12.34", payload["vCBS", ns].InnerText);

            detalhe.DescEvento = new EvFornNaoRealizBPe().DescEvento;
            var validador = new ValidarSchema();
            validador.Validar(detalhe.GerarXML(), "BPe.evFornecNaoRealizBPe_v1.00.xsd", ns);
            Assert.True(validador.Success, validador.ErrorMessage);
        }

        [Theory]
        [Trait("DFe", "BPe")]
        [InlineData(@"..\..\..\BPe\Resources\eventoBPe-110111-cancelamento.xml")]
        [InlineData(@"..\..\..\BPe\Resources\eventoBPe-110115-nao-embarque.xml")]
        [InlineData(@"..\..\..\BPe\Resources\eventoBPe-110116-alteracao-poltrona.xml")]
        [InlineData(@"..\..\..\BPe\Resources\eventoBPe-110117-excesso-bagagem.xml")]
        [InlineData(@"..\..\..\BPe\Resources\eventoBPe-110300-vinc-pgto.xml")]
        [InlineData(@"..\..\..\BPe\Resources\eventoBPe-110301-canc-vinc-pgto.xml")]
        [InlineData(@"..\..\..\BPe\Resources\eventoBPe-412140-tributacao-sn.xml")]
        [InlineData(@"..\..\..\BPe\Resources\eventoBPe-412141-canc-tributacao-sn.xml")]
        public void SerializacaoDesserializacaoEventoBPe(string arqXML)
        {
            Assert.True(File.Exists(arqXML), "Arquivo " + arqXML + " nao foi localizado para a realizacao da serializacao/desserializacao.");

            var doc = new XmlDocument();
            doc.Load(arqXML);

            var bpe = new EventoBPe();
            var xml = bpe.LerXML<EventoBPe>(doc);

            var doc2 = xml.GerarXML();

            Assert.True(doc.InnerText == doc2.InnerText, "XML gerado pela DLL esta diferente do conteudo do arquivo serializado.");
        }

        [Theory]
        [Trait("DFe", "BPe")]
        [InlineData(@"..\..\..\BPe\Resources\procEventoBPe.xml")]
        public void SerializacaoDesserializacaoProcEventoBPe(string arqXML)
        {
            Assert.True(File.Exists(arqXML), "Arquivo " + arqXML + " nao foi localizado para a realizacao da serializacao/desserializacao.");

            var doc = new XmlDocument();
            doc.Load(arqXML);

            var bpe = new ProcEventoBPe();
            var xml = bpe.LerXML<ProcEventoBPe>(doc);

            var doc2 = xml.GerarXML();

            Assert.True(doc.InnerText == doc2.InnerText, "XML gerado pela DLL esta diferente do conteudo do arquivo serializado.");
        }
    }
}
