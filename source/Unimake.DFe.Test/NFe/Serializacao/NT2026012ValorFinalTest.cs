using System.Collections.Generic;
using System.IO;
using System.Linq;
using System.Xml;
using Unimake.Business.DFe;
using Unimake.Business.DFe.Servicos;
using Unimake.Business.DFe.Utility;
using Unimake.Business.DFe.Xml.NFe;
using Xunit;
using NotaFiscal = Unimake.Business.DFe.Xml.NFe.NFe;

namespace Unimake.DFe.Test.NFe.Serializacao
{
    [Trait("DFe", "NFe")]
    public class NT2026012ValorFinalTest
    {
        private const string NamespaceNFe = "http://www.portalfiscal.inf.br/nfe";

        [Fact]
        public void EnviNFeSerializaEValidaCamposNT2026012()
        {
            var lote = CriarLote();
            var inf = lote.NFe[0].InfNFeField;
            var prod = inf.Det[0].Prod;

            prod.VUnComLiq = 80.00m;
            prod.VProdLiq = 80.00;
            prod.VUnComFinal = 115.50m;
            prod.VProdFinal = 115.50;

            prod.VFrete = 10.00;
            prod.VFreteLiq = 8.00;
            prod.VFreteFinal = 11.50;

            prod.VSeg = 5.00;
            prod.VSegLiq = 4.00;
            prod.VSegFinal = 5.80;

            prod.VDesc = 2.00;
            prod.VDescLiq = 1.60;
            prod.VDescFinal = 2.30;

            prod.VOutro = 3.00;
            prod.VOutroLiq = 2.40;
            prod.VOutroFinal = 3.50;

            var total = inf.Total;
            total.VProdLiqTot = 80.00;
            total.VProdFinalTot = 115.50;
            total.VDescLiqTot = 1.60;
            total.VDescFinalTot = 2.30;
            total.VFreteLiqTot = 8.00;
            total.VFreteFinalTot = 11.50;
            total.VSegLiqTot = 4.00;
            total.VSegFinalTot = 5.80;
            total.VOutroLiqTot = 2.40;
            total.VOutroFinalTot = 3.50;

            var xml = lote.GerarXML();
            ValidarSchema(xml, "NFe.enviNFe_v4.00.xsd");

            var prodNodes = xml.GetElementsByTagName("prod")[0].ChildNodes.Cast<XmlElement>().Select(e => e.LocalName).ToList();
            Assert.Equal(new[] { "vProd", "vUnComLiq", "vProdLiq", "vUnComFinal", "vProdFinal", "cEANTrib" },
                prodNodes.Skip(prodNodes.IndexOf("vProd")).Take(6));
            Assert.Equal(new[] { "vFrete", "vFreteLiq", "vFreteFinal", "vSeg", "vSegLiq", "vSegFinal", "vDesc", "vDescLiq", "vDescFinal", "vOutro", "vOutroLiq", "vOutroFinal" },
                prodNodes.Skip(prodNodes.IndexOf("vFrete")).Take(12));

            var totalNodes = xml.GetElementsByTagName("total")[0].ChildNodes.Cast<XmlElement>().Select(e => e.LocalName).ToList();
            Assert.Equal(new[]
            {
                "vProdLiqTot", "vProdFinalTot", "vDescLiqTot", "vDescFinalTot",
                "vFreteLiqTot", "vFreteFinalTot", "vSegLiqTot", "vSegFinalTot",
                "vOutroLiqTot", "vOutroFinalTot", "ICMSTot"
            }, totalNodes.Take(11));

            var lido = XMLUtility.Deserializar<EnviNFe>(xml);
            var prodLido = lido.NFe[0].InfNFeField.Det[0].Prod;
            var totalLido = lido.NFe[0].InfNFeField.Total;
            Assert.Equal(115.50m, prodLido.VUnComFinal);
            Assert.Equal(115.50, prodLido.VProdFinal);
            Assert.Equal(8.00, prodLido.VFreteLiq);
            Assert.Equal(11.50, prodLido.VFreteFinal);
            Assert.Equal(115.50, totalLido.VProdFinalTot);
            Assert.Equal(3.50, totalLido.VOutroFinalTot);
            Assert.Equal(xml.InnerText, lido.GerarXML().InnerText);
        }

        private static EnviNFe CriarLote()
        {
            var doc = new XmlDocument();
            doc.Load(Path.Combine("..", "..", "..", "NFe", "Resources", "99999999999999999999999999999999999999999999-procNFe.xml"));
            var nfe = XMLUtility.Deserializar<NotaFiscal>(doc.GetElementsByTagName("NFe")[0].OuterXml);
            nfe.InfNFeSupl.QrCode = "https://www.exemplo.gov.br/qrcode?p=41250899999999999900000000000000009000000000|3|2|01|0.00|1|12345678901|YWJjZA==";
            return new EnviNFe { Versao = "4.00", IdLote = "1", IndSinc = SimNao.Sim, NFe = new List<NotaFiscal> { nfe } };
        }

        private static void ValidarSchema(XmlDocument xml, string schema)
        {
            var validar = new ValidarSchema();
            validar.Validar(xml, schema, NamespaceNFe);
            Assert.True(validar.Success, validar.ErrorMessage);
        }
    }
}
