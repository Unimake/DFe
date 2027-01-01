using System;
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
            var esperadosIS = new List<string> { "CSTIS=000", "cClassTribIS=000001" };
            var esperadosGIS = new List<string>();
            if (informarCalculo)
            {
                imposto.VBCIS = 0;
                imposto.PIS = 0;
                imposto.VIS = 0;
                esperadosIS.Add("gIS");
                esperadosGIS.AddRange(new[] { "vBCIS=0.00", "pIS=0.0000" });
                if (informarAliquotaEspecifica)
                {
                    imposto.AdRemIS = 0;
                    imposto.UTrib = "KG";
                    imposto.QTrib = 1.5;
                    esperadosGIS.AddRange(new[] { "adRemIS=0.0000", "uTrib=KG", "qTrib=1.5000" });
                }

                esperadosGIS.Add("vIS=0.00");
            }

            var lote = CriarLote(imposto);
            var xml = lote.GerarXML();
            Assert.Equal(esperadosIS, NomesIS(xml));
            if (informarCalculo)
            {
                Assert.Equal(esperadosGIS, CamposGIS(xml));
            }

            ValidarSchema(xml, "NFe.enviNFe_v4.00.xsd");

            var lido = XMLUtility.Deserializar<EnviNFe>(xml);
            Assert.Equal(imposto.QTrib, lido.NFe[0].InfNFeField.Det[0].Imposto.IS.QTrib);
            Assert.Equal(esperadosIS, NomesIS(lido.GerarXML()));
            if (informarCalculo)
            {
                Assert.Equal(esperadosGIS, CamposGIS(lido.GerarXML()));
            }
        }

        [Fact]
        public void EnviNFeSerializaEValidaGruposCompletosNT2026013()
        {
            var imposto = new IS
            {
                CSTIS = "000",
                CClassTribIS = "000001",
                GIS = new GIS
                {
                    VBCIS = 100.00,
                    GInfAlcool = new GInfAlcoolIS
                    {
                        PAlcool = 13.0,
                        VTotalAlcoolFornecido = 5000.00
                    },
                    PIS = 5.0000,
                    AdRemIS = 1.2500,
                    UTrib = "20UN",
                    QTrib = 20,
                    GRed = new GRedIS
                    {
                        PRedAliqIS = 50.0000,
                        PAliqEfetIS = 2.5000
                    },
                    VIS = 27.50,
                    GTribRegular = new GTribRegularIS
                    {
                        CSTRegIS = "000",
                        CClassTribRegIS = "000001",
                        PAliqEfetRegIS = 5.0000,
                        AdRemRegIS = 1.2500,
                        VTribRegIS = 30.00
                    }
                }
            };

            var lote = CriarLote(imposto);
            var xml = lote.GerarXML();
            ValidarSchema(xml, "NFe.enviNFe_v4.00.xsd");

            var lido = XMLUtility.Deserializar<EnviNFe>(xml);
            var gisLido = lido.NFe[0].InfNFeField.Det[0].Imposto.IS.GIS;
            Assert.NotNull(gisLido);
            Assert.NotNull(gisLido.GInfAlcool);
            Assert.Equal(13.0, gisLido.GInfAlcool.PAlcool);
            Assert.Equal(5000.00, gisLido.GInfAlcool.VTotalAlcoolFornecido);
            Assert.NotNull(gisLido.GRed);
            Assert.Equal(50.0000, gisLido.GRed.PRedAliqIS);
            Assert.Equal(2.5000, gisLido.GRed.PAliqEfetIS);
            Assert.NotNull(gisLido.GTribRegular);
            Assert.Equal("000", gisLido.GTribRegular.CSTRegIS);
            Assert.Equal(30.00, gisLido.GTribRegular.VTribRegIS);
            Assert.Equal(xml.InnerText, lido.GerarXML().InnerText);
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
            doc.Load(Path.Combine("..", "..", "..", "NFe", "Resources", "99999999999999999999999999999999999999999999-procNFe.xml"));
            var nfe = XMLUtility.Deserializar<NotaFiscal>(doc.GetElementsByTagName("NFe")[0].OuterXml);
            nfe.InfNFeSupl.QrCode = "https://www.exemplo.gov.br/qrcode?p=41250899999999999900000000000000009000000000|3|2|01|0.00|1|12345678901|YWJjZA==";
            nfe.InfNFeField.Det[0].Imposto.IS = imposto;
            return new EnviNFe { Versao = "4.00", IdLote = "1", IndSinc = SimNao.Sim, NFe = new List<NotaFiscal> { nfe } };
        }

        private static IEnumerable<string> NomesIS(XmlDocument xml)
        {
            var ns = new XmlNamespaceManager(xml.NameTable);
            ns.AddNamespace("n", NamespaceNFe);
            var grupo = xml.SelectSingleNode("/n:enviNFe/n:NFe/n:infNFe/n:det/n:imposto/n:IS", ns);
            Assert.NotNull(grupo);
            return grupo.ChildNodes.Cast<XmlElement>().Select(tag => tag.LocalName == "gIS" ? "gIS" : tag.LocalName + "=" + tag.InnerText);
        }

        private static IEnumerable<string> CamposGIS(XmlDocument xml)
        {
            var ns = new XmlNamespaceManager(xml.NameTable);
            ns.AddNamespace("n", NamespaceNFe);
            var grupo = xml.SelectSingleNode("/n:enviNFe/n:NFe/n:infNFe/n:det/n:imposto/n:IS/n:gIS", ns);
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
