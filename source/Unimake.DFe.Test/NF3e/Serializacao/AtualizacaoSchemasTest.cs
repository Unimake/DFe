using System;
using System.Collections.Generic;
using System.Globalization;
using System.IO;
using System.Linq;
using System.Reflection;
using System.Xml;
using Unimake.Business.DFe;
using Unimake.Business.DFe.Servicos;
using Unimake.Business.DFe.Utility;
using Unimake.Business.DFe.Xml.NF3e;
using Xunit;
using ModeloNF3e = Unimake.Business.DFe.Xml.NF3e.NF3e;

namespace Unimake.DFe.Test.NF3e.Serializacao
{
    public class AtualizacaoSchemasTest
    {
        private const string NamespaceNF3e = "http://www.portalfiscal.inf.br/nf3e";
        private const string ArquivoModelo = @"..\..\..\NF3e\Resources\NF3e_AtualizacaoSchemas.xml";
        private const string CaminhoItem = "/n:NF3e/n:infNF3e/n:NFdet/n:det/n:detItem";
        private const string CaminhoProduto = CaminhoItem + "/n:prod";
        private const string CaminhoTotal = "/n:NF3e/n:infNF3e/n:total";
        private const string CaminhoTotalIBSCBS = "/n:NF3e/n:infNF3e/n:total/n:IBSCBSTot";

#if INTEROP
        [Theory]
        [Trait("DFe", "NF3e")]
        [InlineData(typeof(Prod), 10)]
        [InlineData(typeof(Total), 5)]
        public void CamposFinaisSucedemMembrosComExistentes(Type tipo, int quantidadeEsperada)
        {
            var membros = tipo.GetMethods(BindingFlags.Instance | BindingFlags.Public | BindingFlags.DeclaredOnly)
                .OrderBy(membro => membro.MetadataToken)
                .ToArray();
            var novos = membros.Where(membro => membro.Name.Contains("VItemFinal") || membro.Name.Contains("VProdFinal"));

            Assert.Equal(quantidadeEsperada, novos.Count());
            Assert.Equal(membros.TakeLast(quantidadeEsperada), novos);
        }
#endif

        private static ModeloNF3e LerModelo() => XMLUtility.Deserializar<ModeloNF3e>(File.ReadAllText(ArquivoModelo));

        private static DetItem Item(ModeloNF3e modelo) => modelo.InfNF3e.NFdet[0].Det[1].DetItem;

        private static XmlNode Selecionar(XmlDocument xml, string caminho)
        {
            var namespaces = new XmlNamespaceManager(xml.NameTable);
            namespaces.AddNamespace("n", NamespaceNF3e);
            return xml.SelectSingleNode(caminho, namespaces);
        }

        private static void Validar(XmlDocument xml, string schema = "NF3e.nf3e_v1.00.xsd")
        {
            var validador = new ValidarSchema();
            validador.Validar(xml, schema, NamespaceNF3e);
            Assert.True(validador.Success, validador.ErrorMessage);
        }

        [Fact]
        [Trait("DFe", "NF3e")]
        public void NovoLeiautePreservaConteudoNoRoundTrip()
        {
            var original = new XmlDocument();
            original.Load(ArquivoModelo);
            Validar(original);
            var modelo = XMLUtility.Deserializar<ModeloNF3e>(original);
            Assert.Equal(80.1234567891m, Item(modelo).Prod.VItemLiq);
            Assert.Equal(80.1234567891m, Item(modelo).Prod.VProdLiq);
            Assert.Equal(80.12d, modelo.InfNF3e.Total.VProdLiq);
            Assert.Equal(18.25d, Item(modelo).Imposto.GICMSPrevistoPagtoAntecip.VICMSPrevisto);
            Assert.Equal(100.12d, Item(modelo).GProcRef.GIBSCBS.VBC);
            Assert.Equal(0.10d, Item(modelo).GProcRef.GIBSCBS.VIBSUF);
            Assert.Equal(0d, Item(modelo).GProcRef.GIBSCBS.VIBSMun);
            Assert.Equal(0.90d, Item(modelo).GProcRef.GIBSCBS.VCBS);
            Assert.Equal(2, Item(modelo).GProcRef.GProc.Count);
            Assert.NotNull(Item(modelo).Imposto.IBSCBS.GIBSCBS.GIBSUF);
            var gerado = modelo.GerarXML();
            Assert.Equal(original.InnerText, gerado.InnerText);
            Assert.Equal(gerado.InnerText, XMLUtility.Deserializar<ModeloNF3e>(gerado).GerarXML().InnerText);
            Assert.Null(Selecionar(gerado, "//n:detItemAnt/n:vItemLiq"));
            Assert.Null(Selecionar(gerado, "//n:detItemAnt/n:vProdLiq"));
            Validar(gerado);
        }

        [Theory]
        [Trait("DFe", "NF3e")]
        [InlineData(null)]
        [InlineData("0.00")]
        [InlineData("1234567890123.1234567891")]
        public void ValoresLiquidosDoItemPreservamAusenciaZeroPrecisaoEOrdem(string valor)
        {
            var modelo = LerModelo();
            decimal? numero = valor == null ? (decimal?)null : decimal.Parse(valor, CultureInfo.InvariantCulture);
#if INTEROP
            var numeroEsperado = numero ?? -1;
#else
            var numeroEsperado = numero;
#endif
            Item(modelo).Prod.VItemLiq = numeroEsperado;
            Item(modelo).Prod.VProdLiq = numeroEsperado;
            var xml = modelo.GerarXML();
            var unitario = Selecionar(xml, CaminhoItem + "/n:prod/n:vItemLiq");
            var total = Selecionar(xml, CaminhoItem + "/n:prod/n:vProdLiq");
            Assert.Equal(numero.HasValue, unitario != null);
            Assert.Equal(numero.HasValue, total != null);
            if (numero.HasValue)
            {
                Assert.Equal(valor, unitario.InnerText);
                Assert.Equal(valor, total.InnerText);
                Assert.Equal("vProd", unitario.PreviousSibling.LocalName);
                Assert.Same(total, unitario.NextSibling);
                Assert.Equal("indDevolucao", total.NextSibling.LocalName);
            }
            var lido = XMLUtility.Deserializar<ModeloNF3e>(xml);
            Assert.Equal(numeroEsperado, Item(lido).Prod.VItemLiq);
            Assert.Equal(numeroEsperado, Item(lido).Prod.VProdLiq);
            Validar(xml);
        }

        [Theory]
        [Trait("DFe", "NF3e")]
        [InlineData(null)]
        [InlineData(0d)]
        [InlineData(100.25d)]
        public void TotalLiquidoPreservaAusenciaZeroEOrdem(double? valor)
        {
            var modelo = LerModelo();
#if INTEROP
            var valorEsperado = valor ?? -1;
#else
            var valorEsperado = valor;
#endif
            modelo.InfNF3e.Total.VProdLiq = valorEsperado;
            var xml = modelo.GerarXML();
            var campo = Selecionar(xml, "/n:NF3e/n:infNF3e/n:total/n:vProdLiq");
            Assert.Equal(valor.HasValue, campo != null);
            if (campo != null)
            {
                Assert.Equal(valor.Value.ToString("F2", CultureInfo.InvariantCulture), campo.InnerText);
                Assert.Equal("vProd", campo.PreviousSibling.LocalName);
                Assert.Equal("ICMSTot", campo.NextSibling.LocalName);
            }
            Assert.Equal(valorEsperado, XMLUtility.Deserializar<ModeloNF3e>(xml).InfNF3e.Total.VProdLiq);
            Validar(xml);
        }

        [Theory]
        [Trait("DFe", "NF3e")]
        [InlineData(null, null)]
        [InlineData("0.00", "1234567890123.1234567891")]
        [InlineData("1234567890123.1234567891", "0.00")]
        public void ValoresFinaisDoItemPreservamAusenciaZeroPrecisaoEOrdem(string valorUnitario, string valorProduto)
        {
            var modelo = LerModelo();
            decimal? unitario = valorUnitario == null ? (decimal?)null : decimal.Parse(valorUnitario, CultureInfo.InvariantCulture);
            decimal? produto = valorProduto == null ? (decimal?)null : decimal.Parse(valorProduto, CultureInfo.InvariantCulture);
#if INTEROP
            var unitarioEsperado = unitario ?? -1;
            var produtoEsperado = produto ?? -1;
#else
            var unitarioEsperado = unitario;
            var produtoEsperado = produto;
#endif
            Item(modelo).Prod.VItemFinal = unitarioEsperado;
            Item(modelo).Prod.VProdFinal = produtoEsperado;

            var xml = modelo.GerarXML();
            var campoUnitario = Selecionar(xml, CaminhoProduto + "/n:vItemFinal");
            var campoProduto = Selecionar(xml, CaminhoProduto + "/n:vProdFinal");
            Assert.Equal(valorUnitario, campoUnitario?.InnerText);
            Assert.Equal(valorProduto, campoProduto?.InnerText);
            if (campoUnitario != null)
            {
                Assert.Equal("vProdLiq", campoUnitario.PreviousSibling.LocalName);
                Assert.Same(campoProduto, campoUnitario.NextSibling);
                Assert.Equal("indDevolucao", campoProduto.NextSibling.LocalName);
            }
            Assert.Null(Selecionar(xml, "//n:detItemAnt//n:vItemFinal | //n:detItemAnt//n:vProdFinal"));
            Assert.Null(Selecionar(xml, CaminhoTotal + "/n:vProdFinal"));
            Validar(xml);

            var lido = XMLUtility.Deserializar<ModeloNF3e>(xml);
            Assert.Equal(unitarioEsperado, Item(lido).Prod.VItemFinal);
            Assert.Equal(produtoEsperado, Item(lido).Prod.VProdFinal);
            Assert.Equal(xml.InnerText, lido.GerarXML().InnerText);
        }

        [Theory]
        [Trait("DFe", "NF3e")]
        [InlineData(null)]
        [InlineData("0.00")]
        [InlineData("1234567890123.1234567891")]
        public void TotalFinalPreservaAusenciaZeroPrecisaoEOrdem(string valor)
        {
            var modelo = LerModelo();
            decimal? numero = valor == null ? (decimal?)null : decimal.Parse(valor, CultureInfo.InvariantCulture);
#if INTEROP
            var esperado = numero ?? -1;
#else
            var esperado = numero;
#endif
            modelo.InfNF3e.Total.VProdFinal = esperado;

            var xml = modelo.GerarXML();
            var campo = Selecionar(xml, CaminhoTotal + "/n:vProdFinal");
            Assert.Equal(valor, campo?.InnerText);
            if (campo != null)
            {
                Assert.Equal("vProdLiq", campo.PreviousSibling.LocalName);
                Assert.Equal("ICMSTot", campo.NextSibling.LocalName);
            }
            Assert.Null(Selecionar(xml, CaminhoProduto + "/n:vProdFinal"));
            Validar(xml);

            var lido = XMLUtility.Deserializar<ModeloNF3e>(xml);
            Assert.Equal(esperado, lido.InfNF3e.Total.VProdFinal);
            Assert.Equal(xml.InnerText, lido.GerarXML().InnerText);
        }

        [Theory]
        [Trait("DFe", "NF3e")]
        [InlineData(true, "vItemFinal", "vProdFinal")]
        [InlineData(false, "vProdFinal", "vItemFinal")]
        public void SchemaRejeitaParFinalIncompleto(bool informarUnitario, string campoInformado, string outroCampo)
        {
            var modelo = LerModelo();
            if (informarUnitario)
            {
                Item(modelo).Prod.VItemFinal = 0m;
            }
            else
            {
                Item(modelo).Prod.VProdFinal = 0m;
            }

            var xml = modelo.GerarXML();
            Assert.Equal("0.00", Selecionar(xml, CaminhoProduto + "/n:" + campoInformado)?.InnerText);
            Assert.Null(Selecionar(xml, CaminhoProduto + "/n:" + outroCampo));
            var validador = new ValidarSchema();
            validador.Validar(xml, "NF3e.nf3e_v1.00.xsd", NamespaceNF3e);
            Assert.False(validador.Success);
            Assert.Contains("vProdFinal", validador.ErrorMessage);
        }

        [Theory]
        [Trait("DFe", "NF3e")]
        [InlineData(0d)]
        [InlineData(125.25d)]
        public void ICMSPrevistoSerializaAlternativaComZero(double valor)
        {
            var modelo = LerModelo();
            Item(modelo).Imposto.GICMSPrevistoPagtoAntecip.VICMSPrevisto = valor;
            var xml = modelo.GerarXML();
            var grupo = Selecionar(xml, CaminhoItem + "/n:imposto/n:gICMSPrevistoPagtoAntecip");
            Assert.Equal(valor.ToString("F2", CultureInfo.InvariantCulture), grupo.FirstChild.InnerText);
            Assert.Null(Selecionar(xml, CaminhoItem + "/n:imposto/n:ICMS00"));
            Assert.Equal("PIS", grupo.NextSibling.LocalName);
            Assert.Equal(valor, Item(XMLUtility.Deserializar<ModeloNF3e>(xml)).Imposto.GICMSPrevistoPagtoAntecip.VICMSPrevisto);
            Validar(xml);
        }

        [Theory]
        [Trait("DFe", "NF3e")]
        [InlineData(false)]
        [InlineData(true)]
        public void IBSCBSDoProcessoPreservaAusenciaZeroEOrdem(bool informar)
        {
            var modelo = LerModelo();
            Item(modelo).GProcRef.GIBSCBS = informar ? new GIBSCBSProcRef() : null;
            var xml = modelo.GerarXML();
            var grupo = Selecionar(xml, CaminhoItem + "/n:gProcRef/n:gIBSCBS");
            Assert.Equal(informar, grupo != null);
            if (grupo != null)
            {
                Assert.Equal("vCOFINSEfet", grupo.PreviousSibling.LocalName);
                Assert.Equal("gProc", grupo.NextSibling.LocalName);
                Assert.Equal(new[] { "vBC", "vIBSUF", "vIBSMun", "vCBS" }, grupo.ChildNodes.Cast<XmlNode>().Select(n => n.LocalName));
                Assert.All(grupo.ChildNodes.Cast<XmlNode>(), n => Assert.Equal("0.00", n.InnerText));
                Assert.Equal(0d, Item(XMLUtility.Deserializar<ModeloNF3e>(xml)).GProcRef.GIBSCBS.VCBS);
            }
            else
            {
                Assert.Null(Item(XMLUtility.Deserializar<ModeloNF3e>(xml)).GProcRef.GIBSCBS);
            }
            Assert.Equal(2, Item(XMLUtility.Deserializar<ModeloNF3e>(xml)).GProcRef.GProc.Count);
            Validar(xml);
        }

        public static IEnumerable<object[]> CodigosBeneficio()
        {
            foreach (var cst in new[] { "20", "40", "51", "60", "90" })
            {
                foreach (var codigo in new[] { "PR123456", "PR12345678", "PR1234567", "PR 23456", "PR12345", "PR€23456" })
                {
                    yield return new object[] { cst, codigo, codigo == "PR123456" || codigo == "PR12345678" };
                }
            }
        }

        [Theory]
        [Trait("DFe", "NF3e")]
        [MemberData(nameof(CodigosBeneficio))]
        public void SchemaRestringeBeneficioNosCincoGruposICMS(string cst, string codigo, bool valido)
        {
            var xml = LerModelo().GerarXML();
            var imposto = Selecionar(xml, CaminhoItem + "/n:imposto");
            var grupo = xml.CreateElement("ICMS" + cst, NamespaceNF3e);
            Action<string, string> adicionar = (nome, valor) =>
            {
                var campo = xml.CreateElement(nome, NamespaceNF3e);
                campo.InnerText = valor;
                grupo.AppendChild(campo);
            };
            adicionar("CST", cst);
            if (cst == "20")
            {
                adicionar("pRedBC", "0.00");
                adicionar("vBC", "100.00");
                adicionar("pICMS", "18.00");
                adicionar("vICMS", "18.00");
            }
            else if (cst == "60")
            {
                adicionar("vBCSTRet", "100.00");
                adicionar("pICMSSTRet", "18.0000");
                adicionar("vICMSSTRet", "18.00");
            }
            adicionar("vICMSDeson", "1.00");
            adicionar("cBenef", codigo);
            imposto.ReplaceChild(grupo, Selecionar(xml, CaminhoItem + "/n:imposto/n:gICMSPrevistoPagtoAntecip"));
            var validador = new ValidarSchema();
            validador.Validar(xml, "NF3e.nf3e_v1.00.xsd", NamespaceNF3e);
            Assert.True(validador.Success == valido, validador.ErrorMessage);
            if (!valido)
            {
                Assert.Contains("cBenef", validador.ErrorMessage);
            }
            var lido = Item(XMLUtility.Deserializar<ModeloNF3e>(xml)).Imposto;
            var beneficio = cst == "20" ? lido.ICMS20.CBenef : cst == "40" ? lido.ICMS40.CBenef :
                cst == "51" ? lido.ICMS51.CBenef : cst == "60" ? lido.ICMS60.CBenef : lido.ICMS90.CBenef;
            Assert.Equal(codigo, beneficio);
        }

        [Theory]
        [Trait("DFe", "NF3e")]
        [InlineData(false)]
        [InlineData(true)]
        public void SchemaRejeitaParLiquidoIncompleto(bool informarUnitario)
        {
            var modelo = LerModelo();
#if INTEROP
            Item(modelo).Prod.VItemLiq = informarUnitario ? 0 : -1;
            Item(modelo).Prod.VProdLiq = informarUnitario ? -1 : 0;
#else
            Item(modelo).Prod.VItemLiq = informarUnitario ? (decimal?)0 : null;
            Item(modelo).Prod.VProdLiq = informarUnitario ? null : (decimal?)0;
#endif
            var validador = new ValidarSchema();
            validador.Validar(modelo.GerarXML(), "NF3e.nf3e_v1.00.xsd", NamespaceNF3e);
            Assert.False(validador.Success);
            Assert.Contains("vProdLiq", validador.ErrorMessage);
        }

        [Fact]
        [Trait("DFe", "NF3e")]
        public void SchemaRejeitaICMSPrevistoJuntoComCST()
        {
            var modelo = LerModelo();
            Item(modelo).Imposto.ICMS40 = new ICMS40 { CST = "40" };
            var validador = new ValidarSchema();
            validador.Validar(modelo.GerarXML(), "NF3e.nf3e_v1.00.xsd", NamespaceNF3e);
            Assert.False(validador.Success);
            Assert.Contains("gICMSPrevistoPagtoAntecip", validador.ErrorMessage);
        }

        [Fact]
        [Trait("DFe", "NF3e")]
        public void TotaisDoSimplesNacionalPreservamValoresEOrdem()
        {
            var modelo = LerModelo();
            var total = modelo.InfNF3e.Total.IBSCBSTot;
            Assert.Null(total.GTribSN);
            Assert.Null(Selecionar(modelo.GerarXML(), CaminhoTotalIBSCBS + "/n:gTribSN"));

            total.GTribSN = new GTribSNTot { VIBSSN = 0d, VCBSSN = 32.45d };
            total.GEstornoCred = new GEstornoCred();
            var xml = modelo.GerarXML();
            var grupo = Selecionar(xml, CaminhoTotalIBSCBS + "/n:gTribSN");
            Assert.NotNull(grupo);
            Assert.Equal("gCBS", grupo.PreviousSibling.LocalName);
            Assert.Equal("gEstornoCred", grupo.NextSibling.LocalName);
            Assert.Equal(new[] { "vIBSSN", "vCBSSN" }, grupo.ChildNodes.Cast<XmlNode>().Select(n => n.LocalName));
            Assert.Equal("0.00", Selecionar(xml, CaminhoTotalIBSCBS + "/n:gTribSN/n:vIBSSN").InnerText);
            Assert.Equal("32.45", Selecionar(xml, CaminhoTotalIBSCBS + "/n:gTribSN/n:vCBSSN").InnerText);
            Assert.Null(Selecionar(xml, CaminhoItem + "/n:imposto/n:IBSCBS/n:gTribSN"));
            Validar(xml);

            var lido = XMLUtility.Deserializar<ModeloNF3e>(xml).InfNF3e.Total.IBSCBSTot.GTribSN;
            Assert.Equal(0d, lido.VIBSSN);
            Assert.Equal(32.45d, lido.VCBSSN);
        }

        [Theory]
        [Trait("DFe", "NF3e")]
        [InlineData("fiscal+nf3e@sub.example.com", true)]
        [InlineData("f iscal@example.com", false)]
        [InlineData("fiscal@sub@example.com", false)]
        [InlineData("fiscal@example.c", false)]
        public void SchemaAplicaNovoFormatoAosQuatroEmails(string email, bool valido)
        {
            var modelo = LerModelo();
            modelo.InfNF3e.Emit.EnderEmit.Email = email;
            modelo.InfNF3e.Dest.EnderDest.Email = email;
            modelo.InfNF3e.GFat.EnderCorresp.Email = email;
            modelo.InfNF3e.GRespTec.Email = email;
            var xml = modelo.GerarXML();
            var namespaces = new XmlNamespaceManager(xml.NameTable);
            namespaces.AddNamespace("n", NamespaceNF3e);
            var campos = xml.SelectNodes("//n:email", namespaces).Cast<XmlNode>().ToArray();
            Assert.Equal(new[] { "enderEmit", "enderDest", "enderCorresp", "gRespTec" }, campos.Select(n => n.ParentNode.LocalName));
            Assert.All(campos, n => Assert.Equal(email, n.InnerText));

            var validador = new ValidarSchema();
            validador.Validar(xml, "NF3e.nf3e_v1.00.xsd", NamespaceNF3e);
            Assert.True(validador.Success == valido, validador.ErrorMessage);
            if (!valido)
            {
                Assert.Contains("email", validador.ErrorMessage);
            }
        }

        [Fact]
        [Trait("DFe", "NF3e")]
        public void DocumentoProcessadoPreservaNovosCamposEValidaSchemaRaiz()
        {
            var nf3e = LerModelo();
            Item(nf3e).Prod.VItemFinal = 90.1234567891m;
            Item(nf3e).Prod.VProdFinal = 91.1234567892m;
            nf3e.InfNF3e.Total.VProdFinal = 92.1234567893m;
            nf3e.InfNF3e.Total.IBSCBSTot.GTribSN = new GTribSNTot { VIBSSN = 12.34d, VCBSSN = 56.78d };
            var processado = new NF3eProc
            {
                Versao = "1.00",
#if INTEROP
                DhConexao = new DateTime(2024, 11, 28, 15, 49, 0),
#else
                DhConexao = new DateTimeOffset(2024, 11, 28, 15, 49, 0, TimeSpan.FromHours(-3)),
#endif
                NF3e = nf3e,
                ProtNF3e = new ProtNF3e
                {
                    Versao = "1.00",
                    InfProt = new InfProt
                    {
                        TpAmb = TipoAmbiente.Homologacao,
                        VerAplic = "TESTE",
                        ChNF3e = nf3e.InfNF3e.Chave,
#if INTEROP
                        DhRecbto = new DateTime(2024, 11, 28, 15, 49, 0),
#else
                        DhRecbto = new DateTimeOffset(2024, 11, 28, 15, 49, 0, TimeSpan.FromHours(-3)),
#endif
                        CStat = 100,
                        XMotivo = "Autorizado o uso da NF3e"
                    }
                }
            };
            var xml = processado.GerarXML();
            Validar(xml, "NF3e.procNF3e_v1.00.xsd");
            var lido = XMLUtility.Deserializar<NF3eProc>(xml);
            Assert.Equal(80.1234567891m, Item(lido.NF3e).Prod.VItemLiq);
            Assert.Equal(90.1234567891m, Item(lido.NF3e).Prod.VItemFinal);
            Assert.Equal(91.1234567892m, Item(lido.NF3e).Prod.VProdFinal);
            Assert.Equal(92.1234567893m, lido.NF3e.InfNF3e.Total.VProdFinal);
            Assert.Equal(18.25d, Item(lido.NF3e).Imposto.GICMSPrevistoPagtoAntecip.VICMSPrevisto);
            Assert.Equal(0.90d, Item(lido.NF3e).GProcRef.GIBSCBS.VCBS);
            Assert.Equal(12.34d, lido.NF3e.InfNF3e.Total.IBSCBSTot.GTribSN.VIBSSN);
            Assert.Equal(56.78d, lido.NF3e.InfNF3e.Total.IBSCBSTot.GTribSN.VCBSSN);
            Assert.Equal(xml.InnerText, lido.GerarXML().InnerText);
        }
    }
}
