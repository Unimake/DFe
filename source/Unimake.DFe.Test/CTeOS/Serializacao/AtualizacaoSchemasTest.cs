using System;
using System.IO;
using System.Linq;
using System.Xml;
using Unimake.Business.DFe;
using Unimake.Business.DFe.Servicos;
using Unimake.Business.DFe.Utility;
using Xunit;

namespace Unimake.DFe.Test.CTeOS.Serializacao
{
    public class AtualizacaoSchemasTest
    {
        private const string NamespaceCTe = "http://www.portalfiscal.inf.br/cte";

        private static Unimake.Business.DFe.Xml.CTeOS.CTeOS LerModelo() => XMLUtility.Deserializar<Unimake.Business.DFe.Xml.CTeOS.CTeOS>(File.ReadAllText(@"..\..\..\CTeOS\Resources\CTeOS_AtualizacaoSchemas.xml"));

        private static void Validar(XmlDocument xml)
        {
            var validador = new ValidarSchema();
            validador.Validar(xml, "CTe.cteOS_v4.00.xsd", NamespaceCTe);
            Assert.True(validador.Success, validador.ErrorMessage);
        }

        [Theory]
        [Trait("DFe", "CTeOS")]
        [InlineData(null)]
        [InlineData(0d)]
        [InlineData(100.25d)]
        public void ValorLiquidoPreservaAusenciaZeroEOrdem(double? valor)
        {
            var modelo = LerModelo();
#if INTEROP
            var valorEsperado = valor ?? -1;
#else
            var valorEsperado = valor;
#endif
            modelo.InfCTe.VPrest.VTPrestLiq = valorEsperado;
            var xml = modelo.GerarXML();
            var campos = xml.GetElementsByTagName("vTPrestLiq", NamespaceCTe);
            Assert.Equal(valor.HasValue ? 1 : 0, campos.Count);
            if (valor.HasValue)
            {
                Assert.Equal("vTPrest", campos[0].PreviousSibling.LocalName);
                Assert.Equal("vRec", campos[0].NextSibling.LocalName);
                Assert.Equal(valor.Value.ToString("F2", System.Globalization.CultureInfo.InvariantCulture), campos[0].InnerText);
            }

            Assert.Equal(valorEsperado, XMLUtility.Deserializar<Unimake.Business.DFe.Xml.CTeOS.CTeOS>(xml).InfCTe.VPrest.VTPrestLiq);
            Validar(xml);
        }

        [Theory]
        [Trait("DFe", "CTeOS")]
        [InlineData(0d)]
        [InlineData(125.25d)]
        public void ICMSPrevistoSerializaAlternativaSemICMSNormal(double valor)
        {
            var modelo = LerModelo();
            modelo.InfCTe.Imp.ICMS.GICMSPrevistoPagtoAntecip.VICMSPrevisto = valor;
            var xml = modelo.GerarXML();
            Assert.Equal(0, xml.GetElementsByTagName("ICMS00").Count);
            var grupo = xml.GetElementsByTagName("gICMSPrevistoPagtoAntecip", NamespaceCTe)[0];
            Assert.Equal("ICMS", grupo.ParentNode.LocalName);
            Assert.Equal(valor.ToString("F2", System.Globalization.CultureInfo.InvariantCulture), grupo.FirstChild.InnerText);
            Assert.Equal(valor, XMLUtility.Deserializar<Unimake.Business.DFe.Xml.CTeOS.CTeOS>(xml).InfCTe.Imp.ICMS.GICMSPrevistoPagtoAntecip.VICMSPrevisto);
            Validar(xml);
        }

        [Theory]
        [Trait("DFe", "CTeOS")]
        [InlineData(false)]
        [InlineData(true)]
        public void ValoresDaPrestacaoEDosComponentesSeguemOSchema(bool informar)
        {
            var modelo = LerModelo();
            var prestacao = modelo.InfCTe.VPrest;
            var componente = new Unimake.Business.DFe.Xml.CTeOS.Comp { XNome = "FRETE", VComp = 104.76 };
            prestacao.Comp = new() { componente };
            if (informar)
            {
                prestacao.VTPrestFinal = 113.78;
                prestacao.VRecLiq = 100.25;
                prestacao.VRecFinal = 113.78;
                componente.VCompLiq = 0;
                componente.VCompFinal = 113.78;
            }

            var xml = modelo.GerarXML();
            Validar(xml);
            var grupo = xml.DocumentElement["infCte", NamespaceCTe]["vPrest", NamespaceCTe];
            var valores = informar
                ? new[] { "vTPrest", "vTPrestLiq", "vTPrestFinal", "vRec", "vRecLiq", "vRecFinal", "Comp" }
                : new[] { "vTPrest", "vTPrestLiq", "vRec", "Comp" };
            var camposComp = informar
                ? new[] { "xNome", "vComp", "vCompLiq", "vCompFinal" }
                : new[] { "xNome", "vComp" };
            Assert.Equal(valores, grupo.ChildNodes.Cast<XmlElement>().Select(n => n.LocalName));
            var compXml = grupo["Comp", NamespaceCTe];
            Assert.Equal(camposComp, compXml.ChildNodes.Cast<XmlElement>().Select(n => n.LocalName));
            if (informar)
            {
                Assert.Equal("0.00", compXml["vCompLiq", NamespaceCTe].InnerText);
            }

            var lido = XMLUtility.Deserializar<Unimake.Business.DFe.Xml.CTeOS.CTeOS>(xml).InfCTe.VPrest;
            Assert.Equal(prestacao.VTPrestFinal, lido.VTPrestFinal);
            Assert.Equal(prestacao.VRecLiq, lido.VRecLiq);
            Assert.Equal(prestacao.VRecFinal, lido.VRecFinal);
            var compLido = Assert.Single(lido.Comp);
            Assert.Equal(componente.VCompLiq, compLido.VCompLiq);
            Assert.Equal(componente.VCompFinal, compLido.VCompFinal);
        }

        [Theory]
        [Trait("DFe", "CTeOS")]
        [InlineData(TipoEmissao.ContingenciaOfflineCTe)]
        public void TipoEmissaoNovoDominioSerializaEDesserializa(TipoEmissao tipo)
        {
            var modelo = LerModelo();
            modelo.InfCTe.Ide.TpEmis = tipo;
            var xml = modelo.GerarXML();
            Assert.Equal(((int)tipo).ToString(), xml.GetElementsByTagName("tpEmis")[0].InnerText);
            Assert.Equal(tipo, XMLUtility.Deserializar<Unimake.Business.DFe.Xml.CTeOS.CTeOS>(xml).InfCTe.Ide.TpEmis);
            Validar(xml);
        }

        [Theory]
        [Trait("DFe", "CTeOS")]
        [InlineData(TipoEmissao.ContingenciaFSDA)]
        public void EmissaoLegadaPermaneceLegivelMasSchemaAtualRejeita(TipoEmissao tipo)
        {
            var modelo = LerModelo();
            modelo.InfCTe.Ide.TpEmis = tipo;
            var xml = modelo.GerarXML();
            Assert.Equal(tipo, XMLUtility.Deserializar<Unimake.Business.DFe.Xml.CTeOS.CTeOS>(xml).InfCTe.Ide.TpEmis);
            var validador = new ValidarSchema();
            validador.Validar(xml, "CTe.cteOS_v4.00.xsd", NamespaceCTe);
            Assert.False(validador.Success);
            Assert.Contains("tpEmis", validador.ErrorMessage);
        }

        [Fact]
        [Trait("DFe", "CTeOS")]
        public void EPECContinuaNaoPermitidoNoCTeOS()
        {
            var modelo = LerModelo();
            Assert.Throws<Exception>(() => modelo.InfCTe.Ide.TpEmis = TipoEmissao.ContingenciaEPEC);

            var xml = modelo.GerarXML();
            xml.GetElementsByTagName("tpEmis", NamespaceCTe)[0].InnerText = "4";
            var validador = new ValidarSchema();
            validador.Validar(xml, "CTe.cteOS_v4.00.xsd", NamespaceCTe);
            Assert.False(validador.Success);
            Assert.Contains("tpEmis", validador.ErrorMessage);
        }

        [Theory]
        [Trait("DFe", "CTeOS")]
        [InlineData("PR123456", true)]
        [InlineData("PR12345678", true)]
        [InlineData("PR12345", false)]
        [InlineData("PR1234567", false)]
        public void BeneficioFiscalRespeitaNovoComprimento(string codigo, bool valido)
        {
            var modelo = LerModelo();
            modelo.InfCTe.Imp.ICMS = new Unimake.Business.DFe.Xml.CTeOS.ICMS
            {
                ICMS20 = new Unimake.Business.DFe.Xml.CTeOS.ICMS20 { PRedBC = 10, VBC = 100, PICMS = 12, VICMS = 12, VICMSDeson = 10, CBenef = codigo }
            };
            var xml = modelo.GerarXML();
            var validador = new ValidarSchema();
            validador.Validar(xml, "CTe.cteOS_v4.00.xsd", NamespaceCTe);
            Assert.True(validador.Success == valido, validador.ErrorMessage);
            if (!valido)
            {
                Assert.Contains("cBenef", validador.ErrorMessage);
            }
            Assert.Equal(codigo, XMLUtility.Deserializar<Unimake.Business.DFe.Xml.CTeOS.CTeOS>(xml).InfCTe.Imp.ICMS.ICMS20.CBenef);
        }
    }
}
