using System;
using System.Collections.Generic;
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
    public class ImpostoSeletivoTest
    {
        private const string NamespaceNFe = "http://www.portalfiscal.inf.br/nfe";

        [Theory]
        [InlineData(false, false)]
        [InlineData(true, false)]
        [InlineData(true, true)]
        public void EnviNFePreservaAusenciaDoCalculoEZerosInformados(bool informarCalculo, bool informarAliquotaEspecifica)
        {
            var imposto = new IS { CSTIS = "000", CClassTribIS = "000001" };
            var esperados = new List<string> { "CSTIS=000", "cClassTribIS=000001" };
            if (informarCalculo)
            {
                imposto.VBCIS = 0;
                imposto.PIS = 0;
                imposto.VIS = 0;
                esperados.AddRange(new[] { "vBCIS=0.00", "pIS=0.0000" });
                if (informarAliquotaEspecifica)
                {
                    imposto.AdRemIS = 0;
                    imposto.UTrib = "KG";
                    imposto.QTrib = 1.5;
                    esperados.AddRange(new[] { "adRemIS=0.0000", "uTrib=KG", "qTrib=1.5000" });
                }

                esperados.Add("vIS=0.00");
            }

            var lote = CriarLote(imposto);
            var xml = lote.GerarXML();
            Assert.Equal(esperados, CamposIS(xml));
            ValidarSchema(xml, "NFe.enviNFe_v4.00.xsd");
            ValidarSchema(xml, "NFe.enviNFe_v4.00_monofasia_legado.xsd");

            var lido = XMLUtility.Deserializar<EnviNFe>(xml);
            Assert.Equal(imposto.QTrib, lido.NFe[0].InfNFeField.Det[0].Imposto.IS.QTrib);
            Assert.Equal(esperados, CamposIS(lido.GerarXML()));
        }

        [Theory]
        [InlineData(true)]
        [InlineData(false)]
        public void EnviNFeRejeitaUnidadeEQuantidadeInformadasSeparadamente(bool informarUnidade)
        {
            var imposto = new IS { CSTIS = "000", CClassTribIS = "000001", VBCIS = 1 };
            if (informarUnidade)
            {
                imposto.UTrib = "KG";
            }
            else
            {
                imposto.QTrib = 1;
            }

            var excecao = Assert.Throws<InvalidOperationException>(() => CriarLote(imposto).GerarXML());
            Assert.Contains("Informe uTrib e qTrib em conjunto no grupo IS.", excecao.GetBaseException().Message);
        }

        private static EnviNFe CriarLote(IS imposto)
        {
            var doc = new XmlDocument();
            doc.Load(@"..\..\..\NFe\Resources\99999999999999999999999999999999999999999999-procNFe.xml");
            var nfe = XMLUtility.Deserializar<NotaFiscal>(doc.GetElementsByTagName("NFe")[0].OuterXml);
            nfe.InfNFeSupl.QrCode = "https://www.exemplo.gov.br/qrcode?p=41250899999999999900000000000000009000000000|3|2|01|0.00|1|12345678901|YWJjZA==";
            nfe.InfNFeField.Det[0].Imposto.IS = imposto;
            return new EnviNFe { Versao = "4.00", IdLote = "1", IndSinc = SimNao.Sim, NFe = new List<NotaFiscal> { nfe } };
        }

        private static IEnumerable<string> CamposIS(XmlDocument xml)
        {
            var ns = new XmlNamespaceManager(xml.NameTable);
            ns.AddNamespace("n", NamespaceNFe);
            var grupo = xml.SelectSingleNode("/n:enviNFe/n:NFe/n:infNFe/n:det/n:imposto/n:IS", ns);
            Assert.NotNull(grupo);
            return grupo.ChildNodes.Cast<XmlElement>().Select(tag => tag.LocalName + "=" + tag.InnerText);
        }

        private static void ValidarSchema(XmlDocument xml, string schema)
        {
            var validar = new ValidarSchema();
            validar.Validar(xml, schema, NamespaceNFe);
            Assert.True(validar.Success, validar.ErrorMessage);
        }
    }
}
