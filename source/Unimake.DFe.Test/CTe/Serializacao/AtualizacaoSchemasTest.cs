using System;
using System.IO;
using System.Linq;
using System.Reflection;
using System.Xml;
using Unimake.Business.DFe;
using Unimake.Business.DFe.Servicos;
using Unimake.Business.DFe.Utility;
using Xunit;

namespace Unimake.DFe.Test.CTe.Serializacao
{
    public class AtualizacaoSchemasTest
    {
        private const string NamespaceCTe = "http://www.portalfiscal.inf.br/cte";

#if INTEROP
        [Theory]
        [Trait("DFe", "CTe")]
        [InlineData(typeof(Unimake.Business.DFe.Xml.CTe.VPrest), "get_GetCompCount")]
        [InlineData(typeof(Unimake.Business.DFe.Xml.CTeOS.VPrest), "get_GetCompCount")]
        [InlineData(typeof(Unimake.Business.DFe.Xml.CTeSimp.Det), "get_GetInfDocAntCount")]
        [InlineData(typeof(Unimake.Business.DFe.Xml.CTeSimp.Total), "ShouldSerializeVTotDFeField")]
        public void CamposNovosSaoExpostosDepoisDosMembrosComExistentes(Type tipo, string ultimoMembroExistente)
        {
            var membros = tipo.GetMethods(BindingFlags.Instance | BindingFlags.Public | BindingFlags.DeclaredOnly);
            var ultimo = Assert.Single(membros, membro => membro.Name == ultimoMembroExistente);
            var membrosNovos = membros.Where(membro =>
                membro.Name.Contains("VTPrestFinal") || membro.Name.Contains("VRecLiq") || membro.Name.Contains("VRecFinal"));

            Assert.Equal(15, membrosNovos.Count());
            Assert.All(membrosNovos, membro => Assert.True(membro.MetadataToken > ultimo.MetadataToken, membro.Name));
        }
#endif

        private static Unimake.Business.DFe.Xml.CTe.CTe LerModelo() => XMLUtility.Deserializar<Unimake.Business.DFe.Xml.CTe.CTe>(File.ReadAllText(@"..\..\..\CTe\Resources\CTe_AtualizacaoSchemas.xml"));

        private static void Validar(XmlDocument xml)
        {
            var validador = new ValidarSchema();
            validador.Validar(xml, "CTe.cte_v4.00.xsd", NamespaceCTe);
            Assert.True(validador.Success, validador.ErrorMessage);
        }

        [Theory]
        [Trait("DFe", "CTe")]
        [InlineData(false)]
        [InlineData(true)]
        public void ModalDutoviarioSerializaDataDeReferenciaOpcionalNaOrdemDoSchema(bool informarData)
        {
            var modelo = LerModelo();
            modelo.InfCTe.Ide.Modal = ModalidadeTransporteCTe.Dutoviario;
            var modal = modelo.InfCTe.InfCTeNorm.InfModal;
            modal.Rodo = null;
            modal.Duto = new Unimake.Business.DFe.Xml.CTe.Duto
            {
                DIni = new DateTime(2026, 12, 1),
                DFim = new DateTime(2026, 12, 3),
                ClassDuto = (ClassificacaoDutoviarioCTe)1
            };
            if (informarData)
            {
#if INTEROP
                modal.Duto.DRefPgto = new DateTime(2026, 12, 7, 17, 30, 0);
#else
                modal.Duto.DRefPgto = new DateTimeOffset(2026, 12, 7, 17, 30, 0, TimeSpan.FromHours(-3));
#endif
            }

            var xml = modelo.GerarXML();
            Validar(xml);
            var ns = new XmlNamespaceManager(xml.NameTable);
            ns.AddNamespace("c", NamespaceCTe);
            var grupo = xml.SelectSingleNode("/c:CTe/c:infCte/c:infCTeNorm/c:infModal/c:duto", ns);
            var data = grupo.SelectSingleNode("c:dRefPgto", ns);
            var lido = XMLUtility.Deserializar<Unimake.Business.DFe.Xml.CTe.CTe>(xml).InfCTe.InfCTeNorm.InfModal.Duto;
            if (informarData)
            {
                Assert.NotNull(data);
                Assert.Equal("2026-12-07", data.InnerText);
                Assert.Equal("dFim", data.PreviousSibling.LocalName);
                Assert.Equal("classDuto", data.NextSibling.LocalName);
                Assert.Equal(new DateTime(2026, 12, 7), lido.DRefPgto.Date);
            }
            else
            {
                Assert.Null(data);
                Assert.False(lido.ShouldSerializeDRefPgtoField());
            }

            var xmlModal = new XmlDocument();
            xmlModal.LoadXml(grupo.OuterXml);
            var validador = new ValidarSchema();
            validador.Validar(xmlModal, "CTe.cteModalDutoviario_v4.00.xsd", NamespaceCTe);
            Assert.True(validador.Success, validador.ErrorMessage);
        }

        [Theory]
        [Trait("DFe", "CTe")]
        [InlineData("suporte+cte@fiscal.example.com", true)]
        [InlineData("suporte fiscal@example.com", false)]
        [InlineData("suporte@@example.com", false)]
        [InlineData("suporte@example.c", false)]
        public void EmailDoResponsavelTecnicoSegueRestricaoDoSchema(string email, bool valido)
        {
            var modelo = LerModelo();
            modelo.InfCTe.InfRespTec = new Unimake.Business.DFe.Xml.CTe.InfRespTec
            {
                CNPJ = "00000000000000",
                XContato = "SUPORTE TESTE",
                Email = email,
                Fone = "41900000000"
            };

            var xml = modelo.GerarXML();
            var lido = XMLUtility.Deserializar<Unimake.Business.DFe.Xml.CTe.CTe>(xml);
            Assert.Equal(email, lido.InfCTe.InfRespTec.Email);
            var validador = new ValidarSchema();
            validador.Validar(xml, "CTe.cte_v4.00.xsd", NamespaceCTe);
            Assert.True(validador.Success == valido, validador.ErrorMessage);
            if (!valido)
            {
                Assert.Contains("email", validador.ErrorMessage);
            }
        }

        [Theory]
        [Trait("DFe", "CTe")]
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

            Assert.Equal(valorEsperado, XMLUtility.Deserializar<Unimake.Business.DFe.Xml.CTe.CTe>(xml).InfCTe.VPrest.VTPrestLiq);
            Validar(xml);
        }

        [Theory]
        [Trait("DFe", "CTe")]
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
            Assert.Equal(valor, XMLUtility.Deserializar<Unimake.Business.DFe.Xml.CTe.CTe>(xml).InfCTe.Imp.ICMS.GICMSPrevistoPagtoAntecip.VICMSPrevisto);
            Validar(xml);
        }

        [Theory]
        [Trait("DFe", "CTe")]
        [InlineData(false)]
        [InlineData(true)]
        public void ValoresDaPrestacaoEDosComponentesSeguemOSchema(bool informar)
        {
            var modelo = LerModelo();
            var prestacao = modelo.InfCTe.VPrest;
            var componente = new Unimake.Business.DFe.Xml.CTe.Comp { XNome = "FRETE", VComp = 104.76 };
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

            var lido = XMLUtility.Deserializar<Unimake.Business.DFe.Xml.CTe.CTe>(xml).InfCTe.VPrest;
            Assert.Equal(prestacao.VTPrestFinal, lido.VTPrestFinal);
            Assert.Equal(prestacao.VRecLiq, lido.VRecLiq);
            Assert.Equal(prestacao.VRecFinal, lido.VRecFinal);
            var compLido = Assert.Single(lido.Comp);
            Assert.Equal(componente.VCompLiq, compLido.VCompLiq);
            Assert.Equal(componente.VCompFinal, compLido.VCompFinal);
        }

        [Theory]
        [Trait("DFe", "CTe")]
        [InlineData(TipoEmissao.ContingenciaOfflineCTe)]
        [InlineData(TipoEmissao.RegimeEspecialNFF)]
        [InlineData(TipoEmissao.ContingenciaEPEC)]
        public void TipoEmissaoNovoDominioSerializaEDesserializa(TipoEmissao tipo)
        {
            var modelo = LerModelo();
            modelo.InfCTe.Ide.TpEmis = tipo;
            var xml = modelo.GerarXML();
            Assert.Equal(((int)tipo).ToString(), xml.GetElementsByTagName("tpEmis")[0].InnerText);
            Assert.Equal(tipo, XMLUtility.Deserializar<Unimake.Business.DFe.Xml.CTe.CTe>(xml).InfCTe.Ide.TpEmis);
            Validar(xml);
        }

        [Theory]
        [Trait("DFe", "CTe")]
        [InlineData(TipoEmissao.ContingenciaFSDA)]
        public void EmissaoLegadaPermaneceLegivelMasSchemaAtualRejeita(TipoEmissao tipo)
        {
            var modelo = LerModelo();
            modelo.InfCTe.Ide.TpEmis = tipo;
            var xml = modelo.GerarXML();
            Assert.Equal(tipo, XMLUtility.Deserializar<Unimake.Business.DFe.Xml.CTe.CTe>(xml).InfCTe.Ide.TpEmis);
            var validador = new ValidarSchema();
            validador.Validar(xml, "CTe.cte_v4.00.xsd", NamespaceCTe);
            Assert.False(validador.Success);
            Assert.Contains("tpEmis", validador.ErrorMessage);
        }

        [Theory]
        [Trait("DFe", "CTe")]
        [InlineData("PR123456", true)]
        [InlineData("PR12345678", true)]
        [InlineData("PR12345", false)]
        [InlineData("PR1234567", false)]
        public void BeneficioFiscalRespeitaNovoComprimento(string codigo, bool valido)
        {
            var modelo = LerModelo();
            modelo.InfCTe.Imp.ICMS = new Unimake.Business.DFe.Xml.CTe.ICMS
            {
                ICMS20 = new Unimake.Business.DFe.Xml.CTe.ICMS20 { PRedBC = 10, VBC = 100, PICMS = 12, VICMS = 12, VICMSDeson = 10, CBenef = codigo }
            };
            var xml = modelo.GerarXML();
            var validador = new ValidarSchema();
            validador.Validar(xml, "CTe.cte_v4.00.xsd", NamespaceCTe);
            Assert.True(validador.Success == valido, validador.ErrorMessage);
            if (!valido)
            {
                Assert.Contains("cBenef", validador.ErrorMessage);
            }
            Assert.Equal(codigo, XMLUtility.Deserializar<Unimake.Business.DFe.Xml.CTe.CTe>(xml).InfCTe.Imp.ICMS.ICMS20.CBenef);
        }
    }
}
