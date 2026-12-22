using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using System.Security.Cryptography;
using System.Security.Cryptography.X509Certificates;
using System.Xml;
using Unimake.Business.DFe;
using Unimake.Business.DFe.Security;
using Unimake.Business.DFe.Servicos;
using Unimake.Business.DFe.Utility;
using Unimake.Business.DFe.Xml.NFe;
using Xunit;

namespace Unimake.DFe.Test.NFe.Serializacao
{
    [Trait("DFe", "NFe")]
    public class AtualizacaoSchemaPagamentoTest
    {
        private const string Ns = "http://www.portalfiscal.inf.br/nfe";
        private const string EventoRecurso = @"..\..\..\NFe\Resources\EventoVinculacaoPagamento.xml";

        [Fact]
        public void Evento110300LeGrupoDePagamentoDoXmlDeReferencia()
        {
            var lote = XMLUtility.Deserializar<EnvEvento>(LerEvento110300DeReferencia());
            var evento = Assert.Single(lote.Evento).InfEvento;
            Assert.Equal(TipoEventoNFe.VinculacaoPagamento, evento.TpEvento);
            var detalhe = Assert.IsType<DetEventoVinculacaoPagamento>(evento.DetEvento);
            Assert.Equal(TipoAutor.EmpresaEmitente, detalhe.TpAutor);
            Assert.Equal("TESTE & XML", detalhe.VerAplic);
            ConferirPagamento(detalhe.GPgto);
        }

        [Fact]
        public void Evento110300MantemLeitorNoFechamentoDoGrupo()
        {
            var original = LerEvento110300DeReferencia();
            using var reader = new XmlNodeReader(original.GetElementsByTagName("detEvento", Ns)[0]);
            Assert.True(reader.ReadToFollowing("gPgto", Ns));
            var detalhe = new DetEventoVinculacaoPagamento { XmlReader = reader };
            var propriedade = typeof(DetEventoVinculacaoPagamento).GetProperty(nameof(DetEventoVinculacaoPagamento.GPgto));

            detalhe.SetValue(propriedade);

            Assert.Equal(XmlNodeType.EndElement, reader.NodeType);
            Assert.Equal("gPgto", reader.LocalName);
            Assert.True(reader.Read());
            Assert.Equal(XmlNodeType.EndElement, reader.NodeType);
            Assert.Equal("detEvento", reader.LocalName);
        }

        [Fact]
        public void Evento110300EscreveGrupoDePagamentoConformeXmlEsperado()
        {
            var esperado = LerEvento110300DeReferencia();
            var lote = XMLUtility.Deserializar<EnvEvento>(esperado);
            var detalhe = Assert.IsType<DetEventoVinculacaoPagamento>(Assert.Single(lote.Evento).InfEvento.DetEvento);
            detalhe.GPgto = new EventoPgto
            {
                IdTransacao = "TESTE&TRANSACAO",
                TpMeioPgto = "01",
                CNPJReceb = "00000000000191",
                CNPJBasePSP = "00000000"
            };

            var gerado = lote.GerarXML();
            Assert.Equal(esperado.InnerText, gerado.InnerText);
            var detalheGerado = Documento(gerado.GetElementsByTagName("detEvento", Ns)[0]);
            Assert.Equal(Documento(esperado.GetElementsByTagName("detEvento", Ns)[0]).OuterXml, detalheGerado.OuterXml);
            Validar(detalheGerado, "e110300_v1.00.xsd");

            using var rsa = RSA.Create(2048);
            var pedido = new CertificateRequest("CN=Evento110300Test", rsa, HashAlgorithmName.SHA256, RSASignaturePadding.Pkcs1);
            var agora = DateTimeOffset.UtcNow;
            using var certificado = pedido.CreateSelfSigned(agora.AddDays(-1), agora.AddDays(1));
            AssinaturaDigital.Assinar(gerado, "evento", "infEvento", certificado);
            Validar(gerado, "envEvento_v1.00.xsd");
        }

        [Fact]
        public void Evento110300PreservaPagamentoNaIdaEVoltaDoLote()
        {
            var original = LerEvento110300DeReferencia();
            var lote = XMLUtility.Deserializar<EnvEvento>(original);
            var roundTrip = XMLUtility.Deserializar<EnvEvento>(lote.GerarXML());
            var detalhe = Assert.IsType<DetEventoVinculacaoPagamento>(Assert.Single(roundTrip.Evento).InfEvento.DetEvento);
            ConferirPagamento(detalhe.GPgto);
        }

        [Fact]
        public void Evento110300MantemGrupoDePagamentoAusente()
        {
            var original = LerEvento110300DeReferencia();
            var grupo = original.GetElementsByTagName("gPgto", Ns)[0];
            grupo.ParentNode.RemoveChild(grupo);
            var lote = XMLUtility.Deserializar<EnvEvento>(original);
            var detalhe = Assert.IsType<DetEventoVinculacaoPagamento>(Assert.Single(lote.Evento).InfEvento.DetEvento);
            Assert.Null(detalhe.GPgto);

            var gerado = lote.GerarXML();
            Assert.Equal(Documento(original.GetElementsByTagName("detEvento", Ns)[0]).OuterXml,
                Documento(gerado.GetElementsByTagName("detEvento", Ns)[0]).OuterXml);
        }

        [Fact]
        public void NFePreservaValoresLiquidosICMSPrevistoEListaDePagamentos()
        {
            var nfe = CriarNFe();
            var inf = nfe.InfNFeField;
            var prod = inf.Det[0].Prod;
            prod.VUnComLiq = 1.1234567890m;
            prod.VProdLiq = 0;
            inf.Total.VProdLiqTot = 0;
            inf.Det[0].Imposto.ICMS = new ICMS
            {
                ICMSPrevistoPagtoAntecip = new ICMSPrevistoPagtoAntecip { VICMSPrevisto = 12.34 }
            };
            inf.GPgtoVinc = new GPgtoVinc
            {
                GPgto = new List<GPgto>
                {
                    new GPgto { NPag = 1, IdTransacao = "TESTE&01", TpMeioPgto = "01", CNPJReceb = "00000000000191", CNPJBasePSP = "00000000" },
                    new GPgto { NPag = 990, IdTransacao = "TESTE02", TpMeioPgto = "99", CNPJReceb = "00000000000191", CNPJBasePSP = "00000000" }
                }
            };
            var xml = XMLUtility.Serializar(nfe);
            Assert.Equal("0.00", xml.GetElementsByTagName("vProdLiq")[0].InnerText);
            var filhos = xml.GetElementsByTagName("prod")[0].ChildNodes.Cast<XmlNode>().Select(n => n.LocalName).ToList();
            Assert.Equal(new[] { "vProd", "vUnComLiq", "vProdLiq", "cEANTrib" }, filhos.Skip(filhos.IndexOf("vProd")).Take(4));
            Assert.Equal("vProdLiqTot", xml.GetElementsByTagName("total")[0].FirstChild.LocalName);
            var elementos = xml.GetElementsByTagName("infNFe")[0].ChildNodes.Cast<XmlNode>().Select(n => n.LocalName).ToList();
            Assert.True(elementos.IndexOf("gPgtoVinc") > elementos.IndexOf("pag"));
            Assert.True(elementos.IndexOf("gPgtoVinc") < elementos.IndexOf("infAdic"));
            Validar(xml, "nfe_v4.00.xsd");
            var roundTrip = XMLUtility.Deserializar<Business.DFe.Xml.NFe.NFe>(xml);
            Assert.Equal(1.1234567890m, roundTrip.InfNFeField.Det[0].Prod.VUnComLiq);
            Assert.Equal(12.34, roundTrip.InfNFeField.Det[0].Imposto.ICMS.ICMSPrevistoPagtoAntecip.VICMSPrevisto);
            Assert.Equal(2, roundTrip.InfNFeField.GPgtoVinc.GPgto.Count);
            Assert.Equal(990, roundTrip.InfNFeField.GPgtoVinc.GPgto[1].NPag);
            Assert.Equal("TESTE&01", roundTrip.InfNFeField.GPgtoVinc.GPgto[0].IdTransacao);
            var lote = new EnviNFe { Versao = "4.00", IdLote = "1", IndSinc = SimNao.Sim, NFe = new List<Business.DFe.Xml.NFe.NFe> { roundTrip } };
            Validar(lote.GerarXML(), "enviNFe_v4.00.xsd");
        }

        [Fact]
        public void CamposOpcionaisAusentesNaoGeramValoresDefault()
        {
            var nfe = CriarNFe();
            var xml = XMLUtility.Serializar(nfe);
            foreach (var tag in new[] { "vUnComLiq", "vProdLiq", "vProdLiqTot", "gPgtoVinc", "ICMSPrevistoPagtoAntecip" })
            {
                Assert.Empty(xml.GetElementsByTagName(tag).Cast<XmlNode>());
            }
            Validar(xml, "nfe_v4.00.xsd");
            nfe.InfNFeField.Det[0].Prod.VUnComLiq = 0;
            nfe.InfNFeField.Det[0].Prod.VProdLiq = 0;
            nfe.InfNFeField.Total.VProdLiqTot = 0;
            var zero = XMLUtility.Serializar(XMLUtility.Deserializar<Business.DFe.Xml.NFe.NFe>(XMLUtility.Serializar(nfe)));
            Assert.Single(zero.GetElementsByTagName("vUnComLiq").Cast<XmlNode>());
            Assert.Equal("0.00", zero.GetElementsByTagName("vProdLiqTot")[0].InnerText);
        }

        [Theory]
        [InlineData(110300, true)]
        [InlineData(112120, true)]
        [InlineData(112124, true)]
        [InlineData(112130, true)]
        [InlineData(112140, true)]
        [InlineData(112160, true)]
        [InlineData(211122, true)]
        [InlineData(211124, true)]
        [InlineData(211130, true)]
        [InlineData(211158, true)]
        [InlineData(211170, true)]
        [InlineData(211190, true)]
        [InlineData(412150, true)]
        [InlineData(412154, true)]
        [InlineData(211120, false)]
        [InlineData(412140, false)]
        [InlineData(420110, false)]
        [InlineData(420120, false)]
        [InlineData(420130, false)]
        [InlineData(420140, false)]
        [InlineData(420150, false)]
        [InlineData(420160, false)]
        [InlineData(420170, false)]
        [InlineData(112110, false)]
        public void CancelamentoAplicaDominioAtualEPreservaLeituraLegada(int codigo, bool aceito)
        {
            var original = XMLUtility.Deserializar<EnvEvento>(File.ReadAllText(EventoRecurso));
            original.Evento[0].InfEvento.TpEvento = TipoEventoNFe.Desconhecido;
            original.Evento[0].InfEvento.DetEvento = new DetEventoCancelamentoDeEvento
            {
                Versao = "1.00", COrgaoAutor = UFBrasil.PR, VerAplic = "TESTE", TpEventoAut = (TipoEventoNFe)codigo,
                NProtEvento = "141260000000001"
            };
            original.Evento[0].InfEvento.TpEvento = TipoEventoNFe.CancelamentoDeEvento;
            var xml = original.GerarXML();
            var det = Documento(xml.GetElementsByTagName("detEvento")[0]);
            var validar = new ValidarSchema();
            validar.Validar(det, "NFe.e110001_v1.00.xsd", Ns);
            Assert.Equal(aceito, validar.Success);
            var roundTrip = XMLUtility.Deserializar<EnvEvento>(xml);
            Assert.Equal(codigo, (int)Assert.IsType<DetEventoCancelamentoDeEvento>(roundTrip.Evento[0].InfEvento.DetEvento).TpEventoAut);
            det.DocumentElement.RemoveAttribute("versao");
            validar.Validar(det, "NFe.e110001_v1.00.xsd", Ns);
            Assert.False(validar.Success);
            Assert.Contains("versao", validar.ErrorMessage);
        }

        [Fact]
        public void SchemaExigeParDeValoresLiquidosEGrupoDePagamentoNaoVazio()
        {
            var nfe = CriarNFe();
            nfe.InfNFeField.Det[0].Prod.VUnComLiq = 10;
            var validar = new ValidarSchema();
            validar.Validar(XMLUtility.Serializar(nfe), "NFe.nfe_v4.00.xsd", Ns);
            Assert.False(validar.Success);
            Assert.Contains("vProdLiq", validar.ErrorMessage);
            nfe.InfNFeField.Det[0].Prod.VProdLiq = 10;
            nfe.InfNFeField.GPgtoVinc = new GPgtoVinc { GPgto = new List<GPgto>() };
            validar.Validar(XMLUtility.Serializar(nfe), "NFe.nfe_v4.00.xsd", Ns);
            Assert.False(validar.Success);
            Assert.Contains("gPgto", validar.ErrorMessage);
        }

        [Fact]
        public void Evento110300RespeitaUmaOcorrenciaEAutorEmitente()
        {
            var xml = new XmlDocument();
            xml.Load(EventoRecurso);
            var det = Documento(xml.GetElementsByTagName("detEvento")[0]);
            det.GetElementsByTagName("descEvento")[0].InnerText = "Vinculacao Pagamento";
            Validar(det, "e110300_v1.00.xsd");
            var pgto = det.GetElementsByTagName("gPgto")[0];
            det.DocumentElement.AppendChild(pgto.CloneNode(true));
            var validar = new ValidarSchema();
            validar.Validar(det, "NFe.e110300_v1.00.xsd", Ns);
            Assert.False(validar.Success);
            Assert.Contains("gPgto", validar.ErrorMessage);
            det.DocumentElement.RemoveChild(det.DocumentElement.LastChild);
            det.GetElementsByTagName("tpAutor")[0].InnerText = "2";
            validar.Validar(det, "NFe.e110300_v1.00.xsd", Ns);
            Assert.False(validar.Success);
            Assert.Contains("tpAutor", validar.ErrorMessage);
        }

        [Fact]
        public void LeiauteAtualPreservaIdentificacoesReferenciasEAntecipacoesPorItem()
        {
            const string chave1 = "41261100000000000191550010000000011000000010";
            const string chave2 = "41261100000000000191550010000000021000000020";
            var nfe = CriarNFe();
            var inf = nfe.InfNFeField;
            inf.Ide.TpNFDebito = TipoNFDebito.RetornoRecusaParcialEntrega;
            inf.Emit.GIdentificacaoAdicional = new GIdentificacaoAdicional { CPFAdicional = "00000000191" };
            inf.Emit.GContranotaPR = new GContranotaPR { CIndOpCN = TipoOperacaoContranotaPR.Fixacao };
            inf.Dest = new Dest
            {
                CPF = "00000000191",
                IndIEDest = IndicadorIEDestinatario.NaoContribuinte,
                CCIBObra = "123456789012",
                GIdentificacaoAdicional = new GIdentificacaoAdicional { CNPJAdicional = "00000000000191" }
            };
            var item = inf.Det[0];
            item.Prod.NDPI = "202600000000001";
            item.Prod.TipoBemMovelUsado = IndicadorBemMovelUsado.RevendaBensCapital;
            item.Prod.IdentProd = new IdentProd
            {
                TpIdentProd = TipoIdentificacaoProduto.RENAVAM, CIdentProd = "00123456789", IndAutomotor = SimNao.Nao
            };
#if INTEROP
            item.Prod.IdentProd.AddCIdentProd("00987654321");
            Assert.Equal(2, item.Prod.IdentProd.GetCIdentProdCount);
            Assert.Equal("00987654321", item.Prod.IdentProd.GetCIdentProd(1));
#else
            item.Prod.IdentProd.CIdentProdList.Add("00987654321");
#endif
            item.DFeReferenciado = new DFeReferenciado { ChaveAcesso = chave1, NItem = "1" };
            var segundaRef = new DFeReferenciado { ChaveAcesso = chave2, NItem = "2", IndRefPerda = IndicadorReferenciaPerda.ICMS };
#if INTEROP
            item.AddDFeReferenciado(segundaRef);
            Assert.Equal(2, item.GetDFeReferenciadoCount);
            Assert.Same(segundaRef, item.GetDFeReferenciado(1));
#else
            item.DFeReferenciados.Add(segundaRef);
#endif
            item.GPagAntecipado = new GPagAntecipadoItem
            {
                GRefNFe = new List<GRefNFe> { new GRefNFe { RefNFe = chave1 }, new GRefNFe { RefNFe = chave2 } }
            };

            var xml = XMLUtility.Serializar(nfe);
            Validar(xml, "nfe_v4.00.xsd");
            Validar(GerarDocumentoPagamentos(nfe, true), "enviNFe_v4.00.xsd");
            Assert.Equal("09", xml.GetElementsByTagName("tpNFDebito", Ns)[0].InnerText);
            Assert.Equal("01", xml.GetElementsByTagName("tpIdentProd", Ns)[0].InnerText);
            Assert.Equal("0", xml.GetElementsByTagName("indAutomotor", Ns)[0].InnerText);
            var identificacaoXml = xml.GetElementsByTagName("identProd", Ns)[0];
            Assert.Equal(new[] { "tpIdentProd", "cIdentProd", "cIdentProd", "indAutomotor" },
                identificacaoXml.ChildNodes.Cast<XmlElement>().Select(e => e.LocalName));
            Assert.Equal("3", xml.GetElementsByTagName("indBemMovelUsado", Ns)[0].InnerText);
            Assert.Single(xml.GetElementsByTagName("indRefPerda", Ns).Cast<XmlElement>());
            Assert.Equal(2, xml.GetElementsByTagName("gRefNFe", Ns).Count);

            var lido = XMLUtility.Deserializar<Business.DFe.Xml.NFe.NFe>(xml).InfNFeField;
            Assert.Equal("123456789012", lido.Dest.CCIBObra);
            Assert.Equal("00000000000191", lido.Dest.GIdentificacaoAdicional.CNPJAdicional);
            Assert.Equal("00000000191", lido.Emit.GIdentificacaoAdicional.CPFAdicional);
            Assert.Equal(TipoOperacaoContranotaPR.Fixacao, lido.Emit.GContranotaPR.CIndOpCN);
            var itemLido = lido.Det[0];
            Assert.Equal("202600000000001", itemLido.Prod.NDPI);
            Assert.Equal(TipoIdentificacaoProduto.RENAVAM, itemLido.Prod.IdentProd.TpIdentProd);
            Assert.Equal("00123456789", itemLido.Prod.IdentProd.CIdentProd);
            Assert.Equal(new[] { "00123456789", "00987654321" }, itemLido.Prod.IdentProd.CIdentProdList);
            Assert.Equal(SimNao.Nao, itemLido.Prod.IdentProd.IndAutomotor);
            Assert.Equal(chave1, itemLido.DFeReferenciado.ChaveAcesso);
            Assert.Equal(IndicadorReferenciaPerda.ICMS, itemLido.DFeReferenciados[1].IndRefPerda);
            Assert.Equal(chave2, itemLido.GPagAntecipado.GRefNFe[1].RefNFe);
        }

        [Theory]
        [InlineData(0, true)]
        [InlineData(500, true)]
        [InlineData(501, false)]
        public void LeiauteAtualValidaCardinalidadeDosCodigosDeIdentificacao(int quantidade, bool aceito)
        {
            var nfe = CriarNFe();
            nfe.InfNFeField.Det[0].Prod.IdentProd = new IdentProd
            {
                TpIdentProd = TipoIdentificacaoProduto.RENAVAM,
                CIdentProdList = Enumerable.Range(0, quantidade).Select(i => i.ToString("D3")).ToList()
            };

            var xml = XMLUtility.Serializar(nfe);
            Assert.Equal(quantidade, xml.GetElementsByTagName("cIdentProd", Ns).Count);
            var validar = new ValidarSchema();
            validar.Validar(xml, "NFe.nfe_v4.00.xsd", Ns);
            Assert.Equal(aceito, validar.Success);
            if (!aceito)
            {
                Assert.Contains("cIdentProd", validar.ErrorMessage);
            }
        }

        [Theory]
        [InlineData(null, null)]
        [InlineData(0.0, "0.00")]
        [InlineData(123.45, "123.45")]
        public void LeiauteAtualDistingueBaseTotalAusenteDeZero(double? valor, string esperado)
        {
            var nfe = CriarNFe();
            var totais = new IBSCBSTot { GTribSN = new GTribSNTot { VIBSSN = 10, VCBSSN = 5 } };
            if (valor.HasValue)
            {
                totais.VBCIBSCBS = valor.Value;
            }

            nfe.InfNFeField.Total.IBSCBSTot = totais;
            var xml = XMLUtility.Serializar(nfe);
            Validar(xml, "nfe_v4.00.xsd");
            Validar(GerarDocumentoPagamentos(nfe, true), "enviNFe_v4.00.xsd");
            Assert.Equal(esperado, xml.GetElementsByTagName("vBCIBSCBS", Ns).Cast<XmlElement>().SingleOrDefault()?.InnerText);

            var lida = XMLUtility.Deserializar<Business.DFe.Xml.NFe.NFe>(xml);
            Assert.Equal(valor.GetValueOrDefault(), lida.InfNFeField.Total.IBSCBSTot.VBCIBSCBS);
            Assert.Equal(esperado, XMLUtility.Serializar(lida).GetElementsByTagName("vBCIBSCBS", Ns)
                .Cast<XmlElement>().SingleOrDefault()?.InnerText);
        }

        [Theory]
        [InlineData("112140", "gItemNaoFornecido")]
        [InlineData("112150", null)]
        [InlineData("211110", "gCredPresOper")]
        public void EventosValidamVersaoEUnicidadeDoItem(string codigo, string grupo)
        {
            var original = new XmlDocument();
            original.Load($@"..\..\..\NFe\Resources\envEvento_{codigo}.xml");
            var evento = XMLUtility.Deserializar<EnvEvento>(original);
            var det = Documento(evento.GerarXML().GetElementsByTagName("detEvento", Ns)[0]);
            var schema = $"e{codigo}_v1.00.xsd";
            Validar(det, schema);

            var validar = new ValidarSchema();
            det.DocumentElement.RemoveAttribute("versao");
            validar.Validar(det, "NFe." + schema, Ns);
            Assert.False(validar.Success);
            Assert.Contains("versao", validar.ErrorMessage);
            det.DocumentElement.SetAttribute("versao", "1.00");

            if (grupo != null)
            {
                var itens = det.GetElementsByTagName(grupo, Ns).Cast<XmlElement>().ToArray();
                Assert.True(itens.Length >= 2);
                itens[1].SetAttribute("nItem", itens[0].GetAttribute("nItem"));
                validar.Validar(det, "NFe." + schema, Ns);
                Assert.False(validar.Success);
                Assert.Contains("pk_nItem", validar.ErrorMessage);
            }
        }

        [Theory]
        [InlineData(false)]
        [InlineData(true)]
        public void LeiauteAtualDistingueReducaoDaBaseDadosDoEstornoEDecPag(bool informarOpcionais)
        {
            var nfe = CriarNFe();
            var inf = nfe.InfNFeField;
            var estorno = new GEstornoCredNFe { VIBSEstCred = 1.23, VCBSEstCred = 4.56 };
            var grupo = new GIBSCBS
            {
                VBC = 100, GIBSUF = new GIBSUF(), GIBSMun = new GIBSMun(), GCBS = new GCBS(),
                GRedBC = new GRedBC { VRedBCIBS = 0 }
            };
            var credito = new GCredPresOper { VBCCredPres = 10, CCredPres = "04" };
            if (informarOpcionais)
            {
#if INTEROP
                estorno.DPerda = new DateTime(2026, 12, 1, 15, 30, 0);
#else
                estorno.DPerda = new DateTimeOffset(2026, 12, 1, 15, 30, 0, TimeSpan.FromHours(-3));
#endif
                grupo.GRedBC.VRedBCCBS = 1.25;
                grupo.GCBS.IndTransicao408 = IndicadorTransicao408.FornecimentoTributadoPISCofins;
                credito.XDecPag = DeclaracaoPagamentoCreditoPresumido.ComAcentuacao;
            }
            inf.Det[0].Imposto.IBSCBS = new IBSCBS { CST = "000", CClassTrib = "000001", GIBSCBS = grupo, GEstornoCred = estorno, GCredPresOper = credito };

            var xml = XMLUtility.Serializar(nfe);
            Validar(xml, "nfe_v4.00.xsd");
            Assert.Equal("0.00", xml.GetElementsByTagName("vRedBCIBS", Ns)[0].InnerText);
            foreach (var tag in new[] { "dPerda", "vRedBCCBS", "indTransicao408", "xDecPag" })
            {
                Assert.Equal(informarOpcionais ? 1 : 0, xml.GetElementsByTagName(tag, Ns).Count);
            }
            if (informarOpcionais)
            {
                Assert.Equal("2026-12-01", xml.GetElementsByTagName("dPerda", Ns)[0].InnerText);
                Assert.Equal("1", xml.GetElementsByTagName("indTransicao408", Ns)[0].InnerText);
                Assert.Contains("apropriação", xml.GetElementsByTagName("xDecPag", Ns)[0].InnerText);
            }
            var nfeLida = XMLUtility.Deserializar<Business.DFe.Xml.NFe.NFe>(xml);
            var lido = nfeLida.InfNFeField.Det[0].Imposto.IBSCBS;
            Assert.Equal(0d, lido.GIBSCBS.GRedBC.VRedBCIBS);
            Assert.Equal(1.23, lido.GEstornoCred.VIBSEstCred);
            if (informarOpcionais)
            {
                Assert.Equal(new DateTime(2026, 12, 1), lido.GEstornoCredField.DPerda.Date);
                Assert.Equal(1.25, lido.GIBSCBS.GRedBC.VRedBCCBS);
                Assert.Equal(DeclaracaoPagamentoCreditoPresumido.ComAcentuacao, lido.GCredPresOper.XDecPag);
            }

            var totais = new IBSCBSTot { VBCIBSCBS = 100, GEstornoCred = lido.GEstornoCred };
            nfeLida.InfNFeField.Total.IBSCBSTot = totais;
            var xmlComTotais = XMLUtility.Serializar(nfeLida);
            Validar(xmlComTotais, "nfe_v4.00.xsd");
            Assert.Same(lido.GEstornoCred, totais.GEstornoCred);
            Assert.Equal(informarOpcionais ? 1 : 0, xmlComTotais.GetElementsByTagName("dPerda", Ns).Count);

            var totalXml = (XmlElement)xmlComTotais.GetElementsByTagName("IBSCBSTot", Ns)[0];
            var estornoTotal = totalXml["gEstornoCred", Ns];
            Assert.Equal(new[] { "vIBSEstCred", "vCBSEstCred" }, estornoTotal.ChildNodes.Cast<XmlElement>().Select(e => e.LocalName));
            Assert.Equal("1.23", estornoTotal["vIBSEstCred", Ns].InnerText);
            Assert.Equal("4.56", estornoTotal["vCBSEstCred", Ns].InnerText);

            var totalLido = XMLUtility.Deserializar<Business.DFe.Xml.NFe.NFe>(xmlComTotais).InfNFeField.Total.IBSCBSTot.GEstornoCred;
            Assert.IsType<GEstornoCred>(totalLido);
            Assert.Equal(1.23, totalLido.VIBSEstCred);
            Assert.Equal(4.56, totalLido.VCBSEstCred);
        }

        [Fact]
        public void LeiauteAtualSerializaCompetenciaDaTransferenciaAntesDosValores()
        {
            var nfe = CriarNFe();
            nfe.InfNFeField.Det[0].Imposto.IBSCBS = new IBSCBS
            {
                CST = "800", CClassTrib = "800001",
                GTransfCred = new GTransfCred { CompetApur = "2026-12", VIBS = 10, VCBS = 5 }
            };
            var xml = XMLUtility.Serializar(nfe);
            Validar(xml, "nfe_v4.00.xsd");
            var transferencia = xml.GetElementsByTagName("gTransfCred", Ns)[0];
            Assert.Equal(new[] { "competApur", "vIBS", "vCBS" }, transferencia.ChildNodes.Cast<XmlElement>().Select(e => e.LocalName));
            Assert.Equal("2026-12", XMLUtility.Deserializar<Business.DFe.Xml.NFe.NFe>(xml).InfNFeField.Det[0].Imposto.IBSCBS.GTransfCred.CompetApur);
        }

        [Fact]
        public void Distribuicao135PreservaTiposRemovidosNaAtualizacao()
        {
            var consulta = new DistDFeInt
            {
                Versao = "1.35", TpAmb = TipoAmbiente.Homologacao, CNPJ = "00000000000191",
                CUFAutor = UFBrasil.PR, DistNSU = new DistNSU { UltNSU = "000000000000000" }
            };
            var xml = consulta.GerarXML();
            Validar(xml, "distDFeInt_v1.35.xsd");
            Assert.Equal("000000000000000", XMLUtility.Deserializar<DistDFeInt>(xml).DistNSU.UltNSU);
            var retorno = new RetDistDFeInt
            {
                Versao = "1.35", TpAmb = TipoAmbiente.Homologacao, VerAplic = "TESTE", CStat = 137,
                XMotivo = "Nenhum documento localizado", UltNSU = "000000000000000", MaxNSU = "000000000000000",
                DhRespField = "2026-10-26T10:00:00-03:00"
            };
            Validar(retorno.GerarXML(), "retDistDFeInt_v1.35.xsd");
        }

        [Theory]
        [InlineData("nPag", false)]
        [InlineData("idTransacao", false)]
        [InlineData("nPag", true)]
        [InlineData("idTransacao", true)]
        public void SchemaRejeitaAtributoDuplicadoNosPagamentosVinculados(string atributo, bool validarLote)
        {
            var nfe = CriarNFe();
            nfe.InfNFeField.GPgtoVinc = CriarPagamentosVinculados();
            var pagamentos = nfe.InfNFeField.GPgtoVinc.GPgto;
            if (atributo == "nPag")
            {
                pagamentos[1].NPag = pagamentos[0].NPag;
            }
            else
            {
                pagamentos[1].IdTransacao = pagamentos[0].IdTransacao;
            }

            var validar = new ValidarSchema();
            validar.Validar(GerarDocumentoPagamentos(nfe, validarLote),
                validarLote ? "NFe.enviNFe_v4.00.xsd" : "NFe.nfe_v4.00.xsd", Ns);

            Assert.False(validar.Success, "O schema aceitou o atributo duplicado: " + atributo);
            Assert.Contains("pk_gPgto_" + atributo, validar.ErrorMessage);
        }

        [Theory]
        [InlineData(false)]
        [InlineData(true)]
        public void SchemaAceitaPagamentosVinculadosComAtributosDistintos(bool validarLote)
        {
            var nfe = CriarNFe();
            nfe.InfNFeField.GPgtoVinc = CriarPagamentosVinculados();

            Validar(GerarDocumentoPagamentos(nfe, validarLote),
                validarLote ? "enviNFe_v4.00.xsd" : "nfe_v4.00.xsd");
        }

        private static GPgtoVinc CriarPagamentosVinculados() => new GPgtoVinc
        {
            GPgto = new List<GPgto>
            {
                new GPgto { NPag = 1, IdTransacao = "TRANSACAO-01", TpMeioPgto = "01", CNPJReceb = "00000000000191", CNPJBasePSP = "00000000" },
                new GPgto { NPag = 2, IdTransacao = "TRANSACAO-02", TpMeioPgto = "99", CNPJReceb = "00000000000191", CNPJBasePSP = "00000000" }
            }
        };

        private static XmlDocument GerarDocumentoPagamentos(Business.DFe.Xml.NFe.NFe nfe, bool validarLote) =>
            validarLote
                ? new EnviNFe
                {
                    Versao = "4.00", IdLote = "1", IndSinc = SimNao.Sim,
                    NFe = new List<Business.DFe.Xml.NFe.NFe> { nfe }
                }.GerarXML()
                : XMLUtility.Serializar(nfe);

        private static Business.DFe.Xml.NFe.NFe CriarNFe()
        {
            var doc = new XmlDocument();
            doc.Load(@"..\..\..\NFe\Resources\99999999999999999999999999999999999999999999-procNFe.xml");
            var nfe = XMLUtility.Deserializar<Business.DFe.Xml.NFe.NFe>(doc.GetElementsByTagName("NFe")[0].OuterXml);
            nfe.InfNFeSupl.QrCode = "https://www.exemplo.gov.br/qrcode?p=41250899999999999900000000000000009000000000|3|2|01|0.00|1|12345678901|YWJjZA==";
            return nfe;
        }

        private static XmlDocument Documento(XmlNode node)
        {
            var doc = new XmlDocument();
            doc.AppendChild(doc.ImportNode(node, true));
            return doc;
        }

        private static XmlDocument LerEvento110300DeReferencia()
        {
            var xml = new XmlDocument();
            xml.Load(EventoRecurso);
            return xml;
        }

        private static void ConferirPagamento(EventoPgto pagamento)
        {
            Assert.NotNull(pagamento);
            Assert.Equal("TESTE&TRANSACAO", pagamento.IdTransacao);
            Assert.Equal("01", pagamento.TpMeioPgto);
            Assert.Equal("00000000000191", pagamento.CNPJReceb);
            Assert.Equal("00000000", pagamento.CNPJBasePSP);
        }

        private static void Validar(XmlDocument xml, string schema)
        {
            var validar = new ValidarSchema();
            validar.Validar(xml, "NFe." + schema, Ns);
            Assert.True(validar.Success, validar.ErrorMessage);
        }
    }
}
