using System;
using System.Globalization;
using System.Linq;
using System.Net;
using System.Text.Json.Nodes;
using Unimake.Business.DFe.ConsumirServico.Transport;
using Unimake.Business.DFe.Servicos;
using Unimake.Business.DFe.Xml;
using Unimake.Business.DFe.Xml.AACBS;
using Unimake.DFe.Test.AACBS.Servicos;
using Unimake.DFe.Test.AACBS.Validacao;
using Xunit;
using ServicosAACBS = Unimake.Business.DFe.Servicos.AACBS;
using static Unimake.DFe.Test.AACBS.Servicos.AACBSFluxoDebitosTest;

namespace Unimake.DFe.Test.AACBS.Parsing
{
    [Collection(AACBSExecucaoCollection.Nome)]
    [Trait("DFe", "AACBS")]
    public class AACBSDominiosArquivosTest
    {
        public static TheoryData<TipoConsultaAACBS, TipoAmbiente, string> DominiosValidos
        {
            get
            {
                var dados = new TheoryData<TipoConsultaAACBS, TipoAmbiente, string>();
                foreach (var familia in AACBSDominiosContrato.Familias)
                foreach (var ambiente in AACBSDominiosContrato.Ambientes)
                foreach (var formato in new[] { "inteiro", "decimal", "expoente" })
                    dados.Add(familia, ambiente, formato);
                return dados;
            }
        }

        [Theory]
        [MemberData(nameof(DominiosValidos))]
        public void TodosOsCodigosAtuaisPreservamIntXml100EContratoNoRoundTrip(
            TipoConsultaAACBS familia, TipoAmbiente ambiente, string formato)
        {
            var esperados = AACBSDominiosContrato.Origens(familia).Select(origem => (Origem: origem, Documento: 55))
                .Concat(AACBSDominiosContrato.Documentos.Select(documento => (Origem: 0, Documento: documento))).ToArray();
            var json = CriarArquivo(familia, esperados, formato);
            var transporte = new AACBSTransporteControlado();
            transporte.Enfileirar(HttpStatusCode.OK, json.ToJsonString());
            using var executor = ApiTransportExecutorFactory.Override(() => transporte);
            var pedido = CriarPedido(familia);
            var configuracao = CriarConfiguracao(ambiente);
            using var baixar = formato == "decimal"
                ? new ServicosAACBS.BaixarArquivoRetorno(pedido.GerarXML().OuterXml, configuracao)
                : new ServicosAACBS.BaixarArquivoRetorno(pedido, configuracao);

            baixar.Executar();

            Assert.Equal(HttpStatusCode.OK, baixar.HttpStatusCode);
            ValidarRetorno(baixar, "retBaixarArquivoRetorno");
            var result = baixar.Result;
            var arquivo = SelecionarArquivo(result, familia);
            Assert.Equal(esperados, Codigos(arquivo));
            var raiz = "retArquivo" + familia;
            var xml = arquivo.GerarXML();
            Assert.Equal("1.00", xml.DocumentElement.GetAttribute("versao"));
            Assert.Equal(AACBSFixture.Namespace, xml.DocumentElement.NamespaceURI);
            var validacao = AACBSFixture.ValidarSchemaDe(xml, raiz);
            Assert.True(validacao.Success, validacao.ErrorMessage);
            AACBSArquivosConsultasTest.CompararXml(xml.OuterXml, AACBSFixture.Procurar(baixar.RetornoWSXML, raiz).OuterXml);

            var independente = AACBSFixture.Desserializar(xml, arquivo.GetType());
            Assert.Equal(esperados, Codigos(independente));
            AACBSArquivosConsultasTest.CompararXml(xml.OuterXml, independente.GerarXML().OuterXml);
            var envelope = Assert.IsType<RetBaixarArquivoRetorno>(
                AACBSFixture.Desserializar(baixar.RetornoWSXML, typeof(RetBaixarArquivoRetorno)));
            Assert.Equal(esperados, Codigos(SelecionarArquivo(envelope, familia)));
            AACBSArquivosConsultasTest.CompararXml(baixar.RetornoWSXML.OuterXml, envelope.GerarXML().OuterXml);
#if INTEROP
            if (arquivo is RetArquivoDebitos debitos)
            {
                var periodo = debitos.GetApuracao(0);
                Assert.Equal(esperados.Length, periodo.GetDebitosCount());
                Assert.Equal(esperados[^1].Documento, periodo.GetDebitos(esperados.Length - 1).Documento);
                Assert.Equal(23, periodo.GetDebitos(4).Origem);
            }
            else
            {
                var periodo = ((RetArquivoCreditos)arquivo).GetApuracao(0);
                Assert.Equal(esperados.Length, periodo.GetCreditosCount());
                Assert.Equal(esperados[^1].Documento, periodo.GetCreditos(esperados.Length - 1).Documento);
                Assert.Equal(23, periodo.GetCreditos(2).Origem);
            }
#endif
            var requisicao = Assert.Single(transporte.Requisicoes);
            Assert.Equal("GET", requisicao.Transporte.Method.ToUpperInvariant());
            Assert.Equal(UrlAssinada, requisicao.Transporte.RequestUri);
            Assert.Empty(requisicao.Headers);
        }

        public static TheoryData<TipoConsultaAACBS, TipoAmbiente, string, string> CodigosInvalidos
        {
            get
            {
                var dados = new TheoryData<TipoConsultaAACBS, TipoAmbiente, string, string>();
                foreach (var familia in AACBSDominiosContrato.Familias)
                foreach (var ambiente in AACBSDominiosContrato.Ambientes)
                {
                    foreach (var origem in AACBSDominiosContrato.OrigensInvalidas(familia))
                        dados.Add(familia, ambiente, "origem", origem.ToString(CultureInfo.InvariantCulture));
                    foreach (var documento in AACBSDominiosContrato.DocumentosInvalidos)
                        dados.Add(familia, ambiente, "documento", documento.ToString(CultureInfo.InvariantCulture));
                    foreach (var campo in new[] { "origem", "documento" })
                    {
                        foreach (var token in new[] { "ausente", "null", "true", "{}", "[]", "\"SENTINELA-CODIGO-REMOTO\"", "2147483648", "-2147483649" })
                            dados.Add(familia, ambiente, campo, token);
                        // Não permitir arredondamento de frações quase inteiras.
                        dados.Add(familia, ambiente, campo, campo == "origem" ? "23.000000000000000000000000000001" : "55.000000000000000000000000000001");
                        dados.Add(familia, ambiente, campo, campo == "origem" ? "2.300000000000000000000000000001e1" : "5.500000000000000000000000000001e1");
                        dados.Add(familia, ambiente, campo, campo == "origem" ? "\"23\"" : "\"55\"");
                    }
                }
                return dados;
            }
        }

        [Theory]
        [MemberData(nameof(CodigosInvalidos))]
        public void CodigoInvalidoAposItemValidoLimpaRetornoAnteriorSemRetry(
            TipoConsultaAACBS familia, TipoAmbiente ambiente, string campo, string token)
        {
            var valido = CriarArquivo(familia, new[] { (Origem: 23, Documento: 55), (Origem: 0, Documento: 98) }, "inteiro");
            var invalido = valido.DeepClone();
            var lista = NomeLista(familia);
            var itemInvalido = invalido["apuracao"][0][lista][1].AsObject();
            if (token == "ausente") itemInvalido.Remove(campo);
            else itemInvalido[campo] = JsonNode.Parse(token);
            var transporte = new AACBSTransporteControlado();
            transporte.Enfileirar(HttpStatusCode.OK, valido.ToJsonString());
            transporte.Enfileirar(HttpStatusCode.OK, invalido.ToJsonString());
            using var executor = ApiTransportExecutorFactory.Override(() => transporte);
            using var baixar = new ServicosAACBS.BaixarArquivoRetorno(CriarPedido(familia), CriarConfiguracao(ambiente));
            baixar.Executar();
            Assert.Equal(2, Codigos(SelecionarArquivo(baixar.Result, familia)).Length);
            Assert.NotNull(baixar.RetornoWSXML);
            Assert.False(string.IsNullOrEmpty(baixar.RetornoWSString));
            Assert.Single(transporte.Requisicoes);

            var erro = Assert.Throws<FormatException>(baixar.Executar);

            Assert.Contains(familia.ToString().ToUpperInvariant(), erro.Message);
            Assert.Contains("$.apuracao[]." + lista + "[]." + campo, erro.Message);
            Assert.DoesNotContain("SENTINELA-CODIGO-REMOTO", erro.ToString());
            Assert.Equal(HttpStatusCode.OK, baixar.HttpStatusCode);
            Assert.Null(baixar.RetornoWSXML);
            Assert.True(string.IsNullOrEmpty(baixar.RetornoWSString));
            Assert.Null(baixar.RetornoWSRawString);
            Assert.Null(baixar.RetornoWSStream);
            ConferirResultadoLimpo(baixar.Result);
            ConferirResultadoLimpo(baixar.Result);
            Assert.Equal(2, transporte.Requisicoes.Count);
            Assert.All(transporte.Requisicoes, requisicao => Assert.Equal(UrlAssinada, requisicao.Transporte.RequestUri));
        }

        private static JsonNode CriarArquivo(TipoConsultaAACBS familia, (int Origem, int Documento)[] codigos, string formato)
        {
            var json = JsonNode.Parse(familia == TipoConsultaAACBS.Debitos
                ? JsonArquivo : AACBSArquivosConsultasTest.ArquivoJson(familia));
            json["tiqueteSolicitacao"] = Tiquete;
            var lista = NomeLista(familia);
            var modelo = json["apuracao"][0][lista][0];
            var itens = new JsonArray();
            foreach (var codigo in codigos)
            {
                var item = modelo.DeepClone();
                item["origem"] = Numero(codigo.Origem, formato);
                item["documento"] = Numero(codigo.Documento, formato);
                itens.Add(item);
            }
            json["apuracao"] = new JsonArray(new JsonObject { ["pa"] = "02/2028", [lista] = itens });
            return json;
        }

        private static JsonNode Numero(int codigo, string formato) => JsonNode.Parse(formato switch
        {
            "decimal" => codigo.ToString(CultureInfo.InvariantCulture) + ".0",
            "expoente" => (codigo / 10m).ToString(CultureInfo.InvariantCulture) + "e1",
            _ => codigo.ToString(CultureInfo.InvariantCulture)
        });

        private static string NomeLista(TipoConsultaAACBS familia) => familia == TipoConsultaAACBS.Debitos ? "debitos" : "creditos";

        private static Configuracao CriarConfiguracao(TipoAmbiente ambiente)
        {
            var configuracao = AACBSFluxoDebitosTest.CriarConfiguracao();
            configuracao.TipoAmbiente = ambiente;
            return configuracao;
        }

        private static BaixarArquivoRetorno CriarPedido(TipoConsultaAACBS familia)
        {
            var pedido = CriarPedidoDownload();
            pedido.TipoConsulta = familia;
            return pedido;
        }

        private static XMLBase SelecionarArquivo(RetBaixarArquivoRetorno result, TipoConsultaAACBS familia)
        {
            Assert.Null(result.ErroLocal);
            var arquivos = new XMLBase[] { result.ArquivoDebitos, result.ArquivoCreditos, result.ArquivoPagamentos,
                result.ArquivoRecolhimentos, result.ArquivoDarfAdquirente, result.ArquivoDarfContribuinte };
            var arquivo = Assert.Single(arquivos, item => item != null);
            if (familia == TipoConsultaAACBS.Debitos) Assert.IsType<RetArquivoDebitos>(arquivo);
            else Assert.IsType<RetArquivoCreditos>(arquivo);
            return arquivo;
        }

        private static (int Origem, int Documento)[] Codigos(XMLBase arquivo) => arquivo switch
        {
            RetArquivoDebitos debitos => debitos.Apuracao.SelectMany(periodo => periodo.Debitos)
                .Select(item => (item.Origem, item.Documento)).ToArray(),
            RetArquivoCreditos creditos => creditos.Apuracao.SelectMany(periodo => periodo.Creditos)
                .Select(item => (item.Origem, item.Documento)).ToArray(),
            _ => throw new ArgumentOutOfRangeException(nameof(arquivo))
        };

        private static void ConferirResultadoLimpo(RetBaixarArquivoRetorno result)
        {
            Assert.Equal("SEM_RETORNO", result.ErroLocal.Codigo);
            Assert.Null(result.ArquivoDebitos);
            Assert.Null(result.ArquivoCreditos);
            Assert.Null(result.ArquivoPagamentos);
            Assert.Null(result.ArquivoRecolhimentos);
            Assert.Null(result.ArquivoDarfAdquirente);
            Assert.Null(result.ArquivoDarfContribuinte);
        }
    }
}
