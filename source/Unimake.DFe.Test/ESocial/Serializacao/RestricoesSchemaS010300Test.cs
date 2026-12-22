using System;
using System.Globalization;
using System.IO;
using System.Linq;
using System.Xml;
using System.Xml.Schema;
using System.Xml.Serialization;
using Unimake.Business.DFe;
using Unimake.Business.DFe.Servicos;
using Unimake.Business.DFe.Xml;
using Unimake.Business.DFe.Xml.ESocial;
using Xunit;

namespace Unimake.DFe.Test.ESocial.Serializacao
{
    public class RestricoesSchemaS010300Test
    {
        [Theory]
        [Trait("DFe", "ESocial")]
        [InlineData(false, -1)]
        [InlineData(false, 0)]
        [InlineData(false, 1)]
        [InlineData(true, -1)]
        [InlineData(true, 0)]
        [InlineData(true, 1)]
        public void RegistroEletronicoOpcionalPreservaAusenciaEValoresNaInclusaoEAlteracao(bool alteracao, int codigo)
        {
            var modelo = Ler<ESocial1000>("1000_evtInfoEmpregador-esocial-evt.xml");
            var inclusao = modelo.EvtInfoEmpregador.InfoEmpregador.Inclusao;
            var cadastro = new InfoCadastro
            {
                ClassTrib = inclusao.InfoCadastro.ClassTrib,
                IndDesFolha = inclusao.InfoCadastro.IndDesFolha
            };
            if (codigo >= 0)
            {
                cadastro.IndOptRegEletron = (IndOptRegEletron)codigo;
            }
            inclusao.InfoCadastro = cadastro;
#if INTEROP
            inclusao.IdePeriodo.IniValid = new DateTime(2026, 1, 1);
            inclusao.IdePeriodo.FimValid = DateTime.MinValue;
#else
            inclusao.IdePeriodo.IniValid = new DateTimeOffset(2026, 1, 1, 0, 0, 0, TimeSpan.Zero);
            inclusao.IdePeriodo.FimValid = DateTimeOffset.MinValue;
#endif
            if (alteracao)
            {
                modelo.EvtInfoEmpregador.InfoEmpregador.Alteracao = new Alteracao1000
                {
                    IdePeriodo = inclusao.IdePeriodo,
                    InfoCadastro = cadastro
                };
                modelo.EvtInfoEmpregador.InfoEmpregador.Inclusao = null;
            }
            modelo.Signature = AssinaturaEstrutural();
            var xml = modelo.GerarXML();
            var ns = xml.DocumentElement.NamespaceURI;
            Assert.Equal(codigo < 0 ? 0 : 1, xml.GetElementsByTagName("indOptRegEletron", ns).Count);
            if (codigo >= 0)
            {
                var tag = xml.GetElementsByTagName("indOptRegEletron", ns)[0];
                Assert.Equal(codigo.ToString(), tag.InnerText);
                Assert.Equal("infoCadastro", tag.ParentNode.LocalName);
                Assert.Equal(alteracao ? "alteracao" : "inclusao", tag.ParentNode.ParentNode.LocalName);
                Assert.Equal("indDesFolha", tag.PreviousSibling.LocalName);
            }
            Validar(xml, "evtInfoEmpregador");
            var retorno = modelo.LerXML<ESocial1000>(xml);
            var cadastroRetorno = alteracao ? retorno.EvtInfoEmpregador.InfoEmpregador.Alteracao.InfoCadastro :
                retorno.EvtInfoEmpregador.InfoEmpregador.Inclusao.InfoCadastro;
            Assert.Equal(cadastro.IndOptRegEletron, cadastroRetorno.IndOptRegEletron);
            Assert.Equal(xml.InnerText, retorno.GerarXML().InnerText);
        }

        [Theory]
        [Trait("DFe", "ESocial")]
        [InlineData(null)]
        [InlineData(SimNaoLetra.Sim)]
        [InlineData(SimNaoLetra.Nao)]
        public void AfastamentoSerializaDominioVigenteNoCaminhoCorreto(SimNaoLetra? valor)
        {
#if INTEROP
            var valorEsperado = valor ?? (SimNaoLetra)(-1);
#else
            var valorEsperado = valor;
#endif
            var modelo = Ler<ESocial2230>("2230_evtAfastTemp-esocial-evt.xml");
            modelo.EvtAfastTemp.InfoAfastamento = new InfoAfastamento
            {
                IniAfastamento = new IniAfastamento
                {
#if INTEROP
                    DtIniAfast = new DateTime(2026, 10, 27),
#else
                    DtIniAfast = new DateTimeOffset(2026, 10, 27, 0, 0, 0, TimeSpan.Zero),
#endif
                    CodMotAfast = "01",
                    InfoMesmoMtv = valorEsperado
                }
            };
            modelo.Signature = AssinaturaEstrutural();
            var xml = modelo.GerarXML();
            var tags = xml.GetElementsByTagName("infoMesmoMtv", xml.DocumentElement.NamespaceURI);
            Assert.Equal(valor.HasValue ? 1 : 0, tags.Count);
            if (valor.HasValue)
            {
                Assert.Equal("iniAfastamento", tags[0].ParentNode.LocalName);
                Assert.Equal("infoAfastamento", tags[0].ParentNode.ParentNode.LocalName);
                Assert.Equal("codMotAfast", tags[0].PreviousSibling.LocalName);
            }
            Validar(xml, "evtAfastTemp");
            Assert.Equal(valorEsperado, modelo.LerXML<ESocial2230>(xml).EvtAfastTemp.InfoAfastamento.IniAfastamento.InfoMesmoMtv);
            if (valor.HasValue)
            {
                tags[0].InnerText = "I";
                var validador = new ValidarSchema();
                validador.Validar(xml, "ESocial.S_01_03_00.evtAfastTemp.xsd", xml.DocumentElement.NamespaceURI);
                Assert.False(validador.Success);
                Assert.Contains("infoMesmoMtv", validador.ErrorMessage);
            }
        }

        [Theory]
        [Trait("DFe", "ESocial")]
        [InlineData(typeof(InfoRegPrelim), "DtAdmField", "dtAdm", "evtAdmPrelim", "infoRegPrelim")]
        [InlineData(typeof(InfoCeletista2200), "DtAdmField", "dtAdm", "evtAdmissao", "vinculo/infoRegimeTrab/infoCeletista")]
        [InlineData(typeof(InfoEstatutario2200), "DtExercicioField", "dtExercicio", "evtAdmissao", "vinculo/infoRegimeTrab/infoEstatutario")]
        [InlineData(typeof(InfoDeslig), "DtDesligField", "dtDeslig", "evtDeslig", "infoDeslig")]
        [InlineData(typeof(InfoTSVInicio), "DtInicioField", "dtInicio", "evtTSVInicio", "infoTSVInicio")]
        [InlineData(typeof(InfoTSVTermino), "DtTermField", "dtTerm", "evtTSVTermino", "infoTSVTermino")]
        public void DatasPreservamFormatoEAceitamSomenteLimiteDoTipo1890(Type tipo, string propriedade, string tag, string evento, string grupo)
        {
            var arquivos = new System.Collections.Generic.Dictionary<string, string>
            {
                { "evtAdmPrelim", "2190_evtAdmPrelim-esocial-evt.xml" },
                { "evtAdmissao", "2200_evtAdmissao-esocial-evt.xml" },
                { "evtDeslig", "2299_evtDeslig-esocial-evt.xml" },
                { "evtTSVInicio", "2300_evtTSVInicio-esocial-evt.xml" },
                { "evtTSVTermino", "2399_evtTSVTermino-esocial-evt.xml" }
            };
            var documento = new XmlDocument();
            documento.Load(Path.Combine(@"..\..\..\ESocial\Resources\S_01_03_00", arquivos[evento]));
            var ns = documento.DocumentElement.NamespaceURI;
            var namespaces = new XmlNamespaceManager(documento.NameTable);
            namespaces.AddNamespace("e", ns);
            var no = documento.SelectSingleNode("/e:eSocial/e:" + evento + "/e:" + grupo.Replace("/", "/e:"), namespaces);
            var serializer = new XmlSerializer(tipo, null, Type.EmptyTypes, new XmlRootAttribute(grupo.Substring(grupo.LastIndexOf('/') + 1)), ns);
            object modelo;
            if (tipo == typeof(InfoEstatutario2200))
            {
                // A massa de admissão existente cobre a alternativa celetista do choice.
                modelo = new InfoEstatutario2200 { TpProv = TipoProvimento.NomeacaoCargoEfetivo };
            }
            else
            {
                Assert.NotNull(no);
                using (var reader = new StringReader(no.OuterXml))
                {
                    modelo = serializer.Deserialize(reader);
                }
            }
            var field = tipo.GetProperty(propriedade);
            field.SetValue(modelo, "1890-01-01");
            string xml;
            using (var writer = new StringWriter())
            {
                serializer.Serialize(writer, modelo);
                xml = writer.ToString();
            }
            Assert.Contains("<" + tag + ">1890-01-01</" + tag + ">", xml);
            using (var reader = new StringReader(xml))
            {
                Assert.Equal("1890-01-01", field.GetValue(serializer.Deserialize(reader)));
            }

            // Validação parcial do elemento exato, no fechamento compilado do evento raiz.
            var schemas = new XmlSchemaSet { XmlResolver = null };
            var schema = CarregarSchema(evento + ".xsd");
            schemas.Add(schema);
            schemas.Compile();
            Assert.Equal(ns, schema.TargetNamespace);
            var elemento = (XmlSchemaElement)schemas.GlobalElements[new XmlQualifiedName("eSocial", ns)];
            foreach (var segmento in (evento + "/" + grupo + "/" + tag).Split('/'))
            {
                elemento = EncontrarElemento(((XmlSchemaComplexType)elemento.ElementSchemaType).ContentTypeParticle, segmento);
                Assert.NotNull(elemento);
            }
            Assert.Equal("TS_dt1890", elemento.ElementSchemaType.QualifiedName.Name);
            ValidarData(schemas, elemento, ns, "1890-01-01");
            Assert.Throws<XmlSchemaValidationException>(() => ValidarData(schemas, elemento, ns, "1889-12-31"));
        }

        [Theory]
        [Trait("DFe", "ESocial")]
        [InlineData(0)]
        [InlineData(1)]
        public void VersaoAnteriorPreservaRegistroEletronicoInformado(int codigo)
        {
            var modelo = Ler<ESocial1000>("1000_evtInfoEmpregador-esocial-evt.xml");
            modelo.VersaoSchema = "v_S_01_02_00";
            modelo.EvtInfoEmpregador.InfoEmpregador.Inclusao.InfoCadastro.IndOptRegEletron = (IndOptRegEletron)codigo;
            modelo.Signature = AssinaturaEstrutural();
            var xml = modelo.GerarXML();
            var validador = new ValidarSchema();
            validador.Validar(xml, "ESocial.S_01_02_00.evtInfoEmpregador.xsd", xml.DocumentElement.NamespaceURI);
            Assert.True(validador.Success, validador.ErrorMessage);
        }

        [Theory]
        [Trait("DFe", "ESocial")]
        [InlineData(false, false)]
        [InlineData(false, true)]
        [InlineData(true, false)]
        [InlineData(true, true)]
        public void IndicadorSiafiOpcionalNaInclusaoEAlteracao(bool alteracao, bool utilizaSiafi)
        {
            var modelo = Ler<ESocial1000>("1000_evtInfoEmpregador-esocial-evt.xml");
            var empregador = modelo.EvtInfoEmpregador.InfoEmpregador;
            var inclusao = empregador.Inclusao;
            var cadastro = new InfoCadastro
            {
                ClassTrib = inclusao.InfoCadastro.ClassTrib,
                IndDesFolha = inclusao.InfoCadastro.IndDesFolha
            };
            if (utilizaSiafi)
            {
                cadastro.IndSiafi = IndicativoSimLetra.Sim;
            }
            inclusao.InfoCadastro = cadastro;
            if (alteracao)
            {
                empregador.Alteracao = new Alteracao1000
                {
                    IdePeriodo = inclusao.IdePeriodo,
                    InfoCadastro = cadastro
                };
                empregador.Inclusao = null;
            }

            modelo.Signature = AssinaturaEstrutural();
            var xml = modelo.GerarXML();
            var tags = xml.GetElementsByTagName("indSiafi", xml.DocumentElement.NamespaceURI);
            Assert.Equal(utilizaSiafi ? 1 : 0, tags.Count);
            if (utilizaSiafi)
            {
                Assert.Equal("S", tags[0].InnerText);
                Assert.Equal("indDesFolha", tags[0].PreviousSibling.LocalName);
                Assert.Equal("infoCadastro", tags[0].ParentNode.LocalName);
                Assert.Equal(alteracao ? "alteracao" : "inclusao", tags[0].ParentNode.ParentNode.LocalName);
            }
            Validar(xml, "evtInfoEmpregador");

            var retorno = modelo.LerXML<ESocial1000>(xml).EvtInfoEmpregador.InfoEmpregador;
            var cadastroRetorno = alteracao ? retorno.Alteracao.InfoCadastro : retorno.Inclusao.InfoCadastro;
            Assert.Equal(cadastro.IndSiafi, cadastroRetorno.IndSiafi);
        }

        [Theory]
        [Trait("DFe", "ESocial")]
        [InlineData(false, CodigoIncidenciaTributaria.PaternidadePagoEmpregador, "23")]
        [InlineData(false, CodigoIncidenciaTributaria.PaternidadeDecimoTerceiroEmpregador, "24")]
        [InlineData(false, CodigoIncidenciaTributaria.PaternidadePagoInss, "27")]
        [InlineData(false, CodigoIncidenciaTributaria.PaternidadeDecimoTerceiroInss, "28")]
        [InlineData(true, CodigoIncidenciaTributaria.PaternidadePagoEmpregador, "23")]
        [InlineData(true, CodigoIncidenciaTributaria.PaternidadeDecimoTerceiroEmpregador, "24")]
        [InlineData(true, CodigoIncidenciaTributaria.PaternidadePagoInss, "27")]
        [InlineData(true, CodigoIncidenciaTributaria.PaternidadeDecimoTerceiroInss, "28")]
        public void RubricaPreservaIncidenciaDeSalarioPaternidade(bool alteracao, CodigoIncidenciaTributaria incidencia, string codigo)
        {
            var modelo = Ler<ESocial1010>("1010_evtTabRubrica-esocial-evt.xml");
            var rubrica = modelo.EvtTabRubrica.InfoRubrica;
            var inclusao = rubrica.Inclusao;
            inclusao.IdeRubrica.IniValidField = "2027-01";
            inclusao.IdeRubrica.FimValidField = "2027-01";
            inclusao.DadosRubrica.CodIncCP = incidencia;
            if (alteracao)
            {
                rubrica.Alteracao = new Alteracao1010
                {
                    IdeRubrica = inclusao.IdeRubrica,
                    DadosRubrica = inclusao.DadosRubrica
                };
                rubrica.Inclusao = null;
            }

            modelo.Signature = AssinaturaEstrutural();
            var xml = modelo.GerarXML();
            var tag = Assert.Single(xml.GetElementsByTagName("codIncCP", xml.DocumentElement.NamespaceURI).OfType<XmlElement>());
            Assert.Equal(codigo, tag.InnerText);
            Assert.Equal("dadosRubrica", tag.ParentNode.LocalName);
            Assert.Equal(alteracao ? "alteracao" : "inclusao", tag.ParentNode.ParentNode.LocalName);
            Validar(xml, "evtTabRubrica");

            var retorno = modelo.LerXML<ESocial1010>(xml).EvtTabRubrica.InfoRubrica;
            var dadosRubrica = alteracao ? retorno.Alteracao.DadosRubrica : retorno.Inclusao.DadosRubrica;
            Assert.Equal(incidencia, dadosRubrica.CodIncCP);
        }

        [Fact]
        [Trait("DFe", "ESocial")]
        public void BasesDoTrabalhadorPreservamSalarioPaternidadeNaApuracaoENaReferencia()
        {
            var modelo = Ler<ESocial5001>("5001_evtBasesTrab-esocial-evt.xml");
            modelo.EvtBasesTrab.IdeEvento.PerApur = "2027-01";
            var categoria = modelo.EvtBasesTrab.InfoCp.IdeEstabLot[0].InfoCategIncid[0];
            categoria.InfoBaseCS[0].TpValor = TipoValorInfoBaseCS.ValorSalarioPaternidade;
            categoria.InfoPerRef[0].DetInfoPerRef[0].TpVrPerRef = TipoValorPerRef.ValorSalarioPaternidade;
            modelo.Signature = AssinaturaEstrutural();

            var xml = modelo.GerarXML();
            var ns = xml.DocumentElement.NamespaceURI;
            var tpValor = xml.GetElementsByTagName("tpValor", ns)[0];
            Assert.Equal("infoBaseCS", tpValor.ParentNode.LocalName);
            Assert.Equal("33", tpValor.InnerText);
            var tpVrPerRef = xml.GetElementsByTagName("tpVrPerRef", ns)[0];
            Assert.Equal("detInfoPerRef", tpVrPerRef.ParentNode.LocalName);
            Assert.Equal("33", tpVrPerRef.InnerText);
            Validar(xml, "evtBasesTrab");

            var retorno = modelo.LerXML<ESocial5001>(xml);
            var categoriaRetorno = retorno.EvtBasesTrab.InfoCp.IdeEstabLot[0].InfoCategIncid[0];
            Assert.Equal(TipoValorInfoBaseCS.ValorSalarioPaternidade, categoriaRetorno.InfoBaseCS[0].TpValor);
            Assert.Equal(TipoValorPerRef.ValorSalarioPaternidade, categoriaRetorno.InfoPerRef[0].DetInfoPerRef[0].TpVrPerRef);
        }

        [Theory]
        [Trait("DFe", "ESocial")]
        [InlineData(-1, null)]
        [InlineData(0, "0.00")]
        [InlineData(125.5, "125.50")]
        public void ContribuicoesSociaisPreservamValorOpcionalDeSalarioPaternidade(double valor, string valorXml)
        {
            var modelo = Ler<ESocial5011>("5011_evtCS-esocial-evt.xml");
            modelo.EvtCS.IdeEvento.PerApur = "2027-01";
            var basesCp = modelo.EvtCS.InfoCS.IdeEstab[0].IdeLotacao[0].BasesRemun[0].BasesCp;
            if (valorXml != null)
            {
                basesCp.VrSalPat = valor;
            }
            modelo.Signature = AssinaturaEstrutural();

            var xml = modelo.GerarXML();
            var tags = xml.GetElementsByTagName("vrSalPat", xml.DocumentElement.NamespaceURI).OfType<XmlElement>();
            if (valorXml == null)
            {
                Assert.Empty(tags);
            }
            else
            {
                var tag = Assert.Single(tags);
                Assert.Equal(valorXml, tag.InnerText);
                Assert.Equal("basesCp", tag.ParentNode.LocalName);
                Assert.Equal("vrSalMat", tag.PreviousSibling.LocalName);
            }
            Validar(xml, "evtCS");

            var retorno = modelo.LerXML<ESocial5011>(xml);
            Assert.Equal(valor, retorno.EvtCS.InfoCS.IdeEstab[0].IdeLotacao[0].BasesRemun[0].BasesCp.VrSalPat);
        }

        [Theory]
        [Trait("DFe", "ESocial")]
        [InlineData(2)]
        [InlineData(3)]
        [InlineData(4)]
        [InlineData(5)]
        [InlineData(6)]
        [InlineData(7)]
        [InlineData(9)]
        public void JornadaPreservadaNosEventosDeAdmissaoEAlteracaoDentroEForaDoLote(int codigo)
        {
            var texto = codigo.ToString(CultureInfo.InvariantCulture);
            var admissao = LerEventoComJornada<ESocial2200>("2200_evtAdmissao-esocial-evt.xml", texto);
            var alteracao = LerEventoComJornada<ESocial2206>("2206_evtAltContratual-esocial-evt.xml", texto);
            alteracao.EvtAltContratual.ID = "ID1000000000000002017102608080800002";
            admissao.Signature = AssinaturaEstrutural();
            alteracao.Signature = AssinaturaEstrutural();

            Assert.Equal((TpJornada)codigo, admissao.EvtAdmissao.Vinculo.InfoContrato.HorContratual.TpJornada);
            Assert.Equal((TpJornada)codigo, alteracao.EvtAltContratual.AltContratual.Vinculo.InfoContrato.HorContratual.TpJornada);

            var xmlAdmissao = admissao.GerarXML();
            var xmlAlteracao = alteracao.GerarXML();
            Assert.Equal(texto, ElementoDoEvento(xmlAdmissao, "tpJornada").InnerText);
            Assert.Equal(texto, ElementoDoEvento(xmlAlteracao, "tpJornada").InnerText);
            Validar(xmlAdmissao, "evtAdmissao");
            Validar(xmlAlteracao, "evtAltContratual");

            var empregador = admissao.EvtAdmissao.IdeEmpregador;
            var lote = new ESocialEnvioLoteEventos
            {
                EnvioLoteEventos = new EnvioLoteEventosESocial
                {
                    Grupo = "2",
                    IdeEmpregador = empregador,
                    IdeTransmissor = new IdeTransmissor { TpInsc = empregador.TpInsc, NrInsc = empregador.NrInsc },
                    Eventos = new EventosESocial
                    {
                        Evento =
                        [
                            new EventoESocial { ID = admissao.EvtAdmissao.ID, ESocial2200 = admissao },
                            new EventoESocial { ID = alteracao.EvtAltContratual.ID, ESocial2206 = alteracao }
                        ]
                    }
                }
            };
            var xmlLote = lote.GerarXML();
            var validador = new ValidarSchema();
            validador.Validar(xmlLote, "ESocial.EnvioLoteEventos-v1_1_1.xsd", xmlLote.DocumentElement.NamespaceURI);
            Assert.True(validador.Success, validador.ErrorMessage);

            var eventos = lote.LerXML<ESocialEnvioLoteEventos>(xmlLote).EnvioLoteEventos.Eventos.Evento;
            Assert.Collection(eventos,
                evento => Assert.Equal((TpJornada)codigo, evento.ESocial2200.EvtAdmissao.Vinculo.InfoContrato.HorContratual.TpJornada),
                evento => Assert.Equal((TpJornada)codigo, evento.ESocial2206.EvtAltContratual.AltContratual.Vinculo.InfoContrato.HorContratual.TpJornada));
        }

        [Theory]
        [Trait("DFe", "ESocial")]
        [InlineData(TpJornada.JornadaDSRDomingoEDiaFixo, "13")]
        [InlineData(TpJornada.JornadaDSRDomingoEDiaVariavel, "14")]
        [InlineData(TpJornada.JornadaDSRVariavelComDomingoPeriodico, "15")]
        [InlineData(TpJornada.JornadaDSRFixoComFolgaExtraDomingoPeriodica, "16")]
        [InlineData(TpJornada.JornadaDSRVariavelSemDomingo, "17")]
        [InlineData(TpJornada.JornadaDSRFixoSemDomingo, "18")]
        [InlineData(TpJornada.RegimeCompensatorioDiferenteDe5x2, "19")]
        public void JornadaDeXmlHistoricoAindaPodeSerLidaMasXsdAtualRejeita(TpJornada codigo, string texto)
        {
            var admissao = LerEventoComJornada<ESocial2200>("2200_evtAdmissao-esocial-evt.xml", texto);
            var alteracao = LerEventoComJornada<ESocial2206>("2206_evtAltContratual-esocial-evt.xml", texto);
            admissao.Signature = AssinaturaEstrutural();
            alteracao.Signature = AssinaturaEstrutural();

            Assert.Equal(codigo, admissao.EvtAdmissao.Vinculo.InfoContrato.HorContratual.TpJornada);
            Assert.Equal(codigo, alteracao.EvtAltContratual.AltContratual.Vinculo.InfoContrato.HorContratual.TpJornada);

            foreach (var (xml, evento) in new[] { (admissao.GerarXML(), "evtAdmissao"), (alteracao.GerarXML(), "evtAltContratual") })
            {
                Assert.Equal(texto, ElementoDoEvento(xml, "tpJornada").InnerText);
                var validador = new ValidarSchema();
                validador.Validar(xml, "ESocial.S_01_03_00." + evento + ".xsd", xml.DocumentElement.NamespaceURI);
                Assert.False(validador.Success);
                Assert.Contains("tpJornada", validador.ErrorMessage);
                Assert.Contains("'" + texto + "'", validador.ErrorMessage);
            }
        }

        [Theory]
        [Trait("DFe", "ESocial")]
        [InlineData(0)]
        [InlineData(2)]
        [InlineData(99)]
        public void AnotacaoJudicialPreservaObservacoesEntreIncorporacaoEAfastamento(int quantidade)
        {
            var modelo = Ler<ESocial8200>("8200_evtAnotJud-esocial-evt.xml");
            Assert.Equal(ProcEmiESocial.AppGovernamentalJudiciario, modelo.EvtAnotJud.IdeEvento.ProcEmi);
            var anotacao = modelo.EvtAnotJud.InfoAnotJud;
            var textos = Enumerable.Range(1, quantidade).Select(numero => $"Observação de teste {numero}").ToArray();
            var observacoes = textos.Select(texto => new Observacoes8200 { Observacao = texto });
#if INTEROP
            Assert.Equal(0, anotacao.GetObservacoesCount);
            Assert.Null(anotacao.GetObservacoes(0));
            foreach (var observacao in observacoes)
            {
                anotacao.AddObservacoes(observacao);
            }
#else
            anotacao.Observacoes = observacoes.ToList();
#endif
            modelo.Signature = AssinaturaEstrutural();
            var xml = modelo.GerarXML();
            var grupo = ElementoDoEvento(xml, "infoAnotJud");
            var tags = grupo.ChildNodes.OfType<XmlElement>()
                .Where(tag => tag.LocalName == "observacoes" && tag.NamespaceURI == grupo.NamespaceURI).ToArray();

            Assert.Equal(textos, tags.Select(tag => Assert.Single(tag.ChildNodes.OfType<XmlElement>()).InnerText));
            if (quantidade > 0)
            {
                Assert.Equal("incorporacao", tags[0].PreviousSibling.LocalName);
                Assert.Equal("afastamento", tags[quantidade - 1].NextSibling.LocalName);
            }
            Validar(xml, "evtAnotJud");

            var retorno = modelo.LerXML<ESocial8200>(xml);
            var anotacaoRetorno = retorno.EvtAnotJud.InfoAnotJud;
#if INTEROP
            Assert.Equal(quantidade, anotacaoRetorno.GetObservacoesCount);
            Assert.Equal(textos, Enumerable.Range(0, quantidade).Select(index => anotacaoRetorno.GetObservacoes(index).Observacao));
#else
            Assert.Equal(textos, anotacaoRetorno.Observacoes?.Select(item => item.Observacao) ?? Enumerable.Empty<string>());
#endif
            Assert.Equal(xml.InnerText, retorno.GerarXML().InnerText);

            var empregador = modelo.EvtAnotJud.IdeEmpregador;
            var lote = new ESocialEnvioLoteEventos
            {
                EnvioLoteEventos = new EnvioLoteEventosESocial
                {
                    Grupo = "2",
                    IdeEmpregador = empregador,
                    IdeTransmissor = new IdeTransmissor { TpInsc = empregador.TpInsc, NrInsc = empregador.NrInsc },
                    Eventos = new EventosESocial
                    {
                        Evento = [new EventoESocial { ID = modelo.EvtAnotJud.ID, ESocial8200 = modelo }]
                    }
                }
            };
            var eventosRetorno = lote.LerXML<ESocialEnvioLoteEventos>(lote.GerarXML()).EnvioLoteEventos.Eventos.Evento;
            Assert.Equal(xml.InnerText, Assert.Single(eventosRetorno).ESocial8200.GerarXML().InnerText);
        }

        private static T LerEventoComJornada<T>(string arquivo, string jornada)
            where T : XMLBaseESocial, new()
        {
            var xml = new XmlDocument();
            xml.Load(Path.Combine(@"..\..\..\ESocial\Resources\S_01_03_00", arquivo));
            ElementoDoEvento(xml, "tpJornada").InnerText = jornada;

            return new T().LerXML<T>(xml);
        }

        private static XmlElement ElementoDoEvento(XmlDocument xml, string nome) =>
            Assert.Single(xml.GetElementsByTagName(nome, xml.DocumentElement.NamespaceURI).OfType<XmlElement>());

        private static T Ler<T>(string arquivo) where T : XMLBaseESocial, new()
        {
            var xml = new XmlDocument();
            xml.Load(Path.Combine(@"..\..\..\ESocial\Resources\S_01_03_00", arquivo));
            return new T().LerXML<T>(xml);
        }

        private static void Validar(XmlDocument xml, string evento)
        {
            var validador = new ValidarSchema();
            validador.Validar(xml, "ESocial.S_01_03_00." + evento + ".xsd", xml.DocumentElement.NamespaceURI);
            Assert.True(validador.Success, validador.ErrorMessage);
        }

        private static XmlSchema CarregarSchema(string arquivo)
        {
            const string prefixo = "Unimake.Business.DFe.Xml.Schemas.ESocial.S_01_03_00.";
            using (var stream = typeof(ESocial1000).Assembly.GetManifestResourceStream(prefixo + arquivo))
            {
                Assert.NotNull(stream);
                var schema = XmlSchema.Read(stream, null);
                foreach (XmlSchemaExternal externo in schema.Includes)
                {
                    externo.Schema = CarregarSchema(externo.SchemaLocation);
                }
                return schema;
            }
        }

        private static XmlSchemaElement EncontrarElemento(XmlSchemaParticle particle, string nome)
        {
            if (particle is XmlSchemaElement elemento)
            {
                return elemento.Name == nome ? elemento : null;
            }
            if (particle is XmlSchemaGroupBase grupo)
            {
                foreach (XmlSchemaParticle filho in grupo.Items)
                {
                    var encontrado = EncontrarElemento(filho, nome);
                    if (encontrado != null)
                    {
                        return encontrado;
                    }
                }
            }
            return null;
        }

        private static void ValidarData(XmlSchemaSet schemas, XmlSchemaElement elemento, string ns, string valor)
        {
            var nomes = new NameTable();
            var validator = new XmlSchemaValidator(nomes, schemas, new XmlNamespaceManager(nomes), XmlSchemaValidationFlags.None);
            validator.Initialize(elemento);
            validator.ValidateElement(elemento.Name, ns, null);
            validator.ValidateEndOfAttributes(null);
            validator.ValidateText(valor);
            validator.ValidateEndElement(null);
            validator.EndValidation();
        }

        // Conteúdo sintético para validar apenas a estrutura XMLDSig exigida pelo XSD, sem certificado ou assinatura real.
        private static Signature AssinaturaEstrutural() => new Signature
        {
            SignedInfo = new SignedInfo
            {
                CanonicalizationMethod = new CanonicalizationMethod { Algorithm = "http://www.w3.org/TR/2001/REC-xml-c14n-20010315" },
                SignatureMethod = new SignatureMethod { Algorithm = "http://www.w3.org/2000/09/xmldsig#rsa-sha1" },
                Reference = new Reference
                {
                    DigestMethod = new DigestMethod { Algorithm = "http://www.w3.org/2000/09/xmldsig#sha1" },
                    DigestValue = "AA=="
                }
            },
            SignatureValue = "AA=="
        };
    }
}
