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
