using System.Collections.Generic;
using System.Xml;
using Unimake.Business.DFe.Servicos;
using Unimake.Business.DFe.Utility;
using Unimake.Business.DFe.Xml.NFe;
using Xunit;
using NotaFiscal = Unimake.Business.DFe.Xml.NFe.NFe;

namespace Unimake.DFe.Test.NFe.Serializacao
{
    [Trait("DFe", "NFe")]
    public class TotalItemDescontoTest
    {
        [Fact]
        public void PreservaZeroExplicitoComDescontoIntegralEOutroItemPositivo()
        {
            var baseXml = new XmlDocument();
            baseXml.Load(@"..\..\..\NFe\Resources\99999999999999999999999999999999999999999999-procNFe.xml");
            var nota = XMLUtility.Deserializar<NotaFiscal>(baseXml.GetElementsByTagName("NFe")[0].OuterXml);
            var infNFe = nota.InfNFeField;
            infNFe.Det = new List<Det>
            {
                new Det { NItem = 1, Prod = new Prod { VProd = 100, VDesc = 100 }, VItemField = "0.00" },
                new Det { NItem = 2, Prod = new Prod { VProd = 50 }, VItem = 50 }
            };
            infNFe.Total = new Total { VNFTot = 50 };
            infNFe.Pag = new Pag
            {
                DetPag = new List<DetPag> { new DetPag { TPag = MeioPagamento.Dinheiro, VPag = 50 } }
            };
            var lote = new EnviNFe
            {
                Versao = "4.00", IdLote = "1", IndSinc = SimNao.Sim,
                NFe = new List<NotaFiscal> { nota }
            };

            var xml = lote.GerarXML();
            ConferirTotais(xml);
            ConferirTotais(XMLUtility.Deserializar<EnviNFe>(xml).GerarXML());
        }

        [Fact]
        public void MantemOmissaoQuandoZeroExplicitoNaoFoiInformado()
        {
            var item = new Det();
            Assert.False(item.ShouldSerializeVItemField());

            item.VItemField = "0.00";
            Assert.True(item.ShouldSerializeVItemField());

            item.VItem = 0;
            Assert.False(item.ShouldSerializeVItemField());
        }

        private static void ConferirTotais(XmlDocument xml)
        {
            var ns = new XmlNamespaceManager(xml.NameTable);
            ns.AddNamespace("n", "http://www.portalfiscal.inf.br/nfe");
            Assert.Equal("0.00", xml.SelectSingleNode("//n:det[@nItem='1']/n:vItem", ns)?.InnerText);
            Assert.Equal("50.00", xml.SelectSingleNode("//n:det[@nItem='2']/n:vItem", ns)?.InnerText);
            Assert.Equal("50.00", xml.SelectSingleNode("//n:total/n:vNFTot", ns)?.InnerText);
            Assert.Equal("50.00", xml.SelectSingleNode("//n:pag/n:detPag/n:vPag", ns)?.InnerText);
            Assert.Null(xml.SelectSingleNode("//n:pag/n:vTroco", ns));
        }
    }
}
