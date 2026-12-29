using System.IO;
using System.Linq;
using System.Xml;
using Unimake.Business.DFe;
using Unimake.Business.DFe.Servicos;
using Unimake.Business.DFe.Utility;
using Xunit;
using ModeloCTeSimp = Unimake.Business.DFe.Xml.CTeSimp.CTeSimp;

namespace Unimake.DFe.Test.CTeSimp.Serializacao
{
    public class AtualizacaoSchemasTest
    {
        private const string NamespaceCTe = "http://www.portalfiscal.inf.br/cte";

        private static ModeloCTeSimp LerModelo() => XMLUtility.Deserializar<ModeloCTeSimp>(File.ReadAllText(@"..\..\..\CTeSimp\Resources\CTeSimp_AtualizacaoSchemas.xml"));

        private static void Validar(XmlDocument xml)
        {
            var validador = new ValidarSchema();
            validador.Validar(xml, "CTe.cteSimp_v4.00.xsd", NamespaceCTe);
            Assert.True(validador.Success, validador.ErrorMessage);
        }

        [Fact]
        [Trait("DFe", "CTeSimp")]
        public void TributacaoPorPrestacaoETotaisPreservamCaminhoOrdemEValores()
        {
            var modelo = LerModelo();
            Assert.Equal(3, modelo.InfCTe.Det.Count);
            foreach (var det in modelo.InfCTe.Det)
            {
                Assert.NotNull(det.IBSCBS);
                Assert.Equal(100.25d, det.VPrestLiq);
            }

            var total = modelo.InfCTe.Total;
            Assert.Equal(300.75d, total.VTPrestLiq);
            Assert.Equal(300.75d, total.IBSCBSTot.VBCIBSCBS);
            Assert.Equal(3.01d, total.IBSCBSTot.GIBSTot.GIBSUFTot.VIBSUF);
            Assert.Equal(1.5d, total.IBSCBSTot.GIBSTot.GIBSMunTot.VIBSMun);
            Assert.Equal(4.51d, total.IBSCBSTot.GIBSTot.VIBS);
            Assert.Equal(9.02d, total.IBSCBSTot.GCBSTot.VCBS);
            Assert.Equal(0d, total.IBSCBSTot.GEstornoCred.VIBSEstCred);
            var xml = modelo.GerarXML();
            var ns = new XmlNamespaceManager(xml.NameTable);
            ns.AddNamespace("c", NamespaceCTe);
            Assert.Equal(3, xml.SelectNodes("/c:CTeSimp/c:infCte/c:det/c:IBSCBS", ns).Count);
            Assert.Empty(xml.SelectNodes("/c:CTeSimp/c:infCte/c:imp/c:IBSCBS", ns));
            var grupo = xml.GetElementsByTagName("IBSCBS", NamespaceCTe)[0];
            Assert.Equal("Comp", grupo.PreviousSibling.LocalName);
            Assert.Equal("infNFe", grupo.NextSibling.LocalName);
            Assert.Equal("vTRec", xml.GetElementsByTagName("IBSCBSTot")[0].PreviousSibling.LocalName);
            Assert.Equal(xml.InnerText, XMLUtility.Deserializar<ModeloCTeSimp>(xml).GerarXML().InnerText);
            Validar(xml);
        }

        [Theory]
        [Trait("DFe", "CTeSimp")]
        [InlineData(null)]
        [InlineData(0d)]
        [InlineData(10.25d)]
        public void ValoresLiquidosETotaisOpcionais(double? valor)
        {
            var modelo = LerModelo();
#if INTEROP
            var valorEsperado = valor ?? -1;
#else
            var valorEsperado = valor;
#endif
            foreach (var det in modelo.InfCTe.Det)
            {
                det.VPrestLiq = valorEsperado;
            }
            modelo.InfCTe.Total.VTPrestLiq = valorEsperado;
            modelo.InfCTe.Total.IBSCBSTot = null;
            var xml = modelo.GerarXML();
            Assert.Equal(valor.HasValue ? 3 : 0, xml.GetElementsByTagName("vPrestLiq").Count);
            Assert.Equal(valor.HasValue ? 1 : 0, xml.GetElementsByTagName("vTPrestLiq").Count);
            Assert.Equal(0, xml.GetElementsByTagName("IBSCBSTot").Count);
            var lido = XMLUtility.Deserializar<ModeloCTeSimp>(xml);
            Assert.Equal(valorEsperado, lido.InfCTe.Det[0].VPrestLiq);
            Assert.Equal(valorEsperado, lido.InfCTe.Total.VTPrestLiq);
            Validar(xml);
        }

        [Theory]
        [Trait("DFe", "CTeSimp")]
        [InlineData(false)]
        [InlineData(true)]
        public void ValoresDoDetalheEDosTotaisSeguemOSchema(bool informar)
        {
            var modelo = LerModelo();
            var det = modelo.InfCTe.Det[0];
            var comp = Assert.Single(det.Comp);
            var total = modelo.InfCTe.Total;
            total.VTotDFe = 341.34;
            if (informar)
            {
                det.VTPrestFinal = 113.78;
                det.VRecLiq = 100.25;
                det.VRecFinal = 113.78;
                comp.VCompLiq = 100.25;
                comp.VCompFinal = 113.78;
                total.VTPrestFinal = 341.34;
                total.VRecLiq = 300.75;
                total.VRecFinal = 341.34;
            }

            var xml = modelo.GerarXML();
            Validar(xml);
            var infCte = xml.DocumentElement["infCte", NamespaceCTe];
            var detXml = infCte["det", NamespaceCTe];
            var nomesDet = informar
                ? new[] { "vPrest", "vPrestLiq", "vTPrestFinal", "vRec", "vRecLiq", "vRecFinal", "Comp", "IBSCBS" }
                : new[] { "vPrest", "vPrestLiq", "vRec", "Comp", "IBSCBS" };
            var nosDet = detXml.ChildNodes.Cast<XmlElement>().SkipWhile(n => n.LocalName != "vPrest").Take(nomesDet.Length);
            Assert.Equal(nomesDet, nosDet.Select(n => n.LocalName));
            var compXml = detXml["Comp", NamespaceCTe];
            var nomesComp = informar
                ? new[] { "xNome", "vComp", "vCompLiq", "vCompFinal" }
                : new[] { "xNome", "vComp" };
            Assert.Equal(nomesComp, compXml.ChildNodes.Cast<XmlElement>().Select(n => n.LocalName));
            var nomesTotal = informar
                ? new[] { "vTPrest", "vTPrestLiq", "vTPrestFinal", "vTRec", "vRecLiq", "vRecFinal", "IBSCBSTot", "vTotDFe" }
                : new[] { "vTPrest", "vTPrestLiq", "vTRec", "IBSCBSTot", "vTotDFe" };
            Assert.Equal(nomesTotal, infCte["total", NamespaceCTe].ChildNodes.Cast<XmlElement>().Select(n => n.LocalName));
            Assert.Equal(informar ? 2 : 0, xml.GetElementsByTagName("vTPrestFinal", NamespaceCTe).Count);

            var lido = XMLUtility.Deserializar<ModeloCTeSimp>(xml).InfCTe;
            Assert.Equal(det.VTPrestFinal, lido.Det[0].VTPrestFinal);
            Assert.Equal(det.VRecLiq, lido.Det[0].VRecLiq);
            Assert.Equal(det.VRecFinal, lido.Det[0].VRecFinal);
            var compLido = Assert.Single(lido.Det[0].Comp);
            Assert.Equal(comp.VCompLiq, compLido.VCompLiq);
            Assert.Equal(comp.VCompFinal, compLido.VCompFinal);
            Assert.Equal(total.VTPrestFinal, lido.Total.VTPrestFinal);
            Assert.Equal(total.VRecLiq, lido.Total.VRecLiq);
            Assert.Equal(total.VRecFinal, lido.Total.VRecFinal);
        }

        [Theory]
        [Trait("DFe", "CTeSimp")]
        [InlineData(TipoEmissao.ContingenciaOfflineCTe)]
        [InlineData(TipoEmissao.RegimeEspecialNFF)]
        public void TipoEmissaoNovoDominio(TipoEmissao tipo)
        {
            var modelo = LerModelo();
            modelo.InfCTe.Ide.TpEmis = tipo;
            var xml = modelo.GerarXML();
            Assert.Equal(tipo, XMLUtility.Deserializar<ModeloCTeSimp>(xml).InfCTe.Ide.TpEmis);
            Validar(xml);
        }

        [Fact]
        [Trait("DFe", "CTeSimp")]
        public void EPECEmDesativacaoPermaneceAceitoPeloSchemaAtual()
        {
            var modelo = LerModelo();
            modelo.InfCTe.Ide.TpEmis = TipoEmissao.ContingenciaEPEC;
            var xml = modelo.GerarXML();
            Assert.Equal("4", xml.GetElementsByTagName("tpEmis", NamespaceCTe)[0].InnerText);
            Assert.Equal(TipoEmissao.ContingenciaEPEC, XMLUtility.Deserializar<ModeloCTeSimp>(xml).InfCTe.Ide.TpEmis);
            Assert.Equal(xml.InnerText, XMLUtility.Deserializar<ModeloCTeSimp>(xml).GerarXML().InnerText);
            Validar(xml);
        }
    }
}
