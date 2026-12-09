using System;
using System.Collections.Generic;
using System.Net;
using System.Text.Json;
using System.Xml;
using Unimake.Business.DFe.Xml.AACBS;

namespace Unimake.Business.DFe.Servicos.AACBS
{
    internal static partial class RespostaAACBS
    {
        private const string DarfGerado = "DARF_GERADO";
        private const string DadosDeEntradaInvalidos = "DADOS_DE_ENTRADA_INVALIDOS";

        internal static RetGerarDarfAdquirente DarfAdquirente(JsonElement json, HttpStatusCode status)
        {
            var abertura = AberturaDarf(json, status);
            return new RetGerarDarfAdquirente
            {
                TiqueteSolicitacao = abertura.Tiquete,
                TEASegundos = abertura.TEA,
                CodigoErro = abertura.CodigoErro,
                MensagemErro = abertura.MensagemErro,
                DadosInvalidos = abertura.DadosInvalidos
            };
        }

        internal static RetGerarDarfContribuinte DarfContribuinte(JsonElement json, HttpStatusCode status)
        {
            var abertura = AberturaDarf(json, status);
            return new RetGerarDarfContribuinte
            {
                TiqueteSolicitacao = abertura.Tiquete,
                TEASegundos = abertura.TEA,
                CodigoErro = abertura.CodigoErro,
                MensagemErro = abertura.MensagemErro,
                DadosInvalidos = abertura.DadosInvalidos
            };
        }

        private static (string Tiquete, int? TEA, string CodigoErro, string MensagemErro, List<DadoInvalidoAACBS> DadosInvalidos)
            AberturaDarf(JsonElement json, HttpStatusCode status)
        {
            var objeto = new Objeto(json, "$");
            if (status == HttpStatusCode.Created)
            {
                objeto.Aceitar("tiqueteSolicitacao", "tEASegundos");
                var tiquete = TextoDarf(objeto, "tiqueteSolicitacao");
                var estimativa = objeto.Inteiro("tEASegundos");
                if (estimativa < -1) throw objeto.Invalido("tEASegundos");
                return (tiquete, estimativa, null, null, null);
            }

            if (!FalhaHttp(status)) throw new CampoInvalidoException("$");
            objeto.Aceitar("codigoErro", "mensagemErro", "dadosInvalidos");
            return (null, null, TextoDarf(objeto, "codigoErro"), TextoDarf(objeto, "mensagemErro"),
                objeto.DadosInvalidosEstruturados());
        }

        private static RetArquivoDarfAdquirente ArquivoDarfAdquirente(JsonElement json, HttpStatusCode status, string tiqueteEnviado)
        {
            var (objeto, tiquete, codigo) = CabecalhoArquivoDarf(json, status, tiqueteEnviado);
            var retorno = new RetArquivoDarfAdquirente { TiqueteSolicitacao = tiquete, CdRetorno = codigo };
            if (codigo == DarfGerado)
            {
                // O JSON Schema do RAD permite a ausência de cada um dos grupos de sucesso.
                if (objeto.Tem("darf"))
                {
                    var darf = DadosDarf(objeto);
                    retorno.Darf = new GerarDarfAdquirenteDadosDarf
                    {
                        ChavePIX = TextoDarf(darf, "chavePIX"),
                        CodigoBarras = TextoDarf(darf, "codigoBarras"),
                        LinkDarfPDF = LinkDarf(darf)
                    };
                }
                if (objeto.Tem("informacoesPagamento"))
                {
                    var pagamento = objeto.Grupo("informacoesPagamento");
                    pagamento.Aceitar("dataVencimento", "dataMaximaPagamento", "valorDarfPrincipal", "valorDarfTotal");
                    var data = DataPagamentoDarf(pagamento);
                    retorno.InformacoesPagamento = new GerarDarfAdquirenteInformacoesPagamento
                    {
                        DataMaximaPagamento = data.Maxima,
                        DataVencimento = data.Vencimento,
                        ValorDarfPrincipal = pagamento.Valor("valorDarfPrincipal"),
                        ValorDarfTotal = pagamento.Valor("valorDarfTotal")
                    };
                }
            }
            else
            {
                (retorno.Mensagem, retorno.DadosInvalidos) = ErroDarf(json, objeto, codigo);
            }
            return retorno;
        }

        private static RetArquivoDarfContribuinte ArquivoDarfContribuinte(JsonElement json, HttpStatusCode status, string tiqueteEnviado)
        {
            var (objeto, tiquete, codigo) = CabecalhoArquivoDarf(json, status, tiqueteEnviado);
            var retorno = new RetArquivoDarfContribuinte { TiqueteSolicitacao = tiquete, CdRetorno = codigo };
            if (codigo != DarfGerado)
            {
                (retorno.Mensagem, retorno.DadosInvalidos) = ErroDarf(json, objeto, codigo);
                return retorno;
            }

            var darf = DadosDarf(objeto);
            var pagamento = objeto.Grupo("informacoesPagamento");
            pagamento.Aceitar("dataVencimento", "dataMaximaPagamento", "valorDarfPrincipal",
                "valorDarfMulta", "valorDarfJuros", "valorDarfTotal");
            var data = DataPagamentoDarf(pagamento);
            retorno.Darf = new GerarDarfContribuinteDadosDarf
            {
                ChavePIX = TextoDarf(darf, "chavePIX"),
                CodigoBarras = TextoDarf(darf, "codigoBarras"),
                LinkDarfPDF = LinkDarf(darf)
            };
            retorno.InformacoesPagamento = new GerarDarfContribuinteInformacoesPagamento
            {
                DataMaximaPagamento = data.Maxima,
                DataVencimento = data.Vencimento,
                ValorDarfPrincipal = pagamento.Valor("valorDarfPrincipal"),
                ValorDarfMulta = pagamento.Valor("valorDarfMulta"),
                ValorDarfJuros = pagamento.Valor("valorDarfJuros"),
                ValorDarfTotal = pagamento.Valor("valorDarfTotal")
            };
            return retorno;
        }

        private static (Objeto Campos, string Tiquete, string Codigo) CabecalhoArquivoDarf(JsonElement json,
            HttpStatusCode status, string tiqueteEnviado)
        {
            if (status != HttpStatusCode.OK) throw new CampoInvalidoException("$");
            var objeto = new Objeto(json, "$");
            var codigo = objeto.Texto("cdRetorno");
            switch (codigo)
            {
                case DarfGerado:
                    objeto.Aceitar("tiqueteSolicitacao", "cdRetorno", "darf", "informacoesPagamento");
                    break;

                case "DFE_NAO_ENCONTRADO":
                case "VALOR_PARCIAL_SUPERIOR_DFE":
                case "CNPJ_NAO_ADQUIRENTE":
                case DadosDeEntradaInvalidos:
                    objeto.Aceitar("tiqueteSolicitacao", "cdRetorno", "mensagem", "dadosInvalidos");
                    break;

                default:
                    throw objeto.Invalido("cdRetorno");
            }
            var tiquete = TextoDarf(objeto, "tiqueteSolicitacao");
            if (!string.Equals(tiquete, tiqueteEnviado, StringComparison.Ordinal))
                throw objeto.Invalido("tiqueteSolicitacao");
            return (objeto, tiquete, codigo);
        }

        private static Objeto DadosDarf(Objeto objeto)
        {
            var darf = objeto.Grupo("darf");
            darf.Aceitar("chavePIX", "codigoBarras", "linkDarfPDF");
            return darf;
        }

        private static string TextoDarf(Objeto objeto, string nome)
        {
            var texto = objeto.Texto(nome);
            if (texto.Length == 0) throw objeto.Invalido(nome);
            return texto;
        }

        private static string LinkDarf(Objeto objeto)
        {
            var link = TextoDarf(objeto, "linkDarfPDF");
            if (!Uri.TryCreate(link, UriKind.Absolute, out var uri) || !uri.IsWellFormedOriginalString())
                throw objeto.Invalido("linkDarfPDF");
            return link;
        }

        private static (string Maxima, string Vencimento) DataPagamentoDarf(Objeto pagamento)
        {
            // O HTML e o schema publicam nomes diferentes para a mesma escolha de data civil.
            var maxima = pagamento.Tem("dataMaximaPagamento");
            var vencimento = pagamento.Tem("dataVencimento");
            if (maxima == vencimento) throw pagamento.Invalido("dataVencimento");

            var nome = maxima ? "dataMaximaPagamento" : "dataVencimento";
            var data = DataCivilArquivo(pagamento, nome);
            if (maxima) return (data, null);
            return (null, data);
        }

        private static (string Mensagem, List<string> DadosInvalidos) ErroDarf(JsonElement json, Objeto objeto, string codigo)
        {
            var mensagem = TextoDarf(objeto, "mensagem");
            if (!json.TryGetProperty("dadosInvalidos", out var invalidos))
            {
                if (codigo == DadosDeEntradaInvalidos) throw objeto.Invalido("dadosInvalidos");
                return (mensagem, null);
            }
            if (invalidos.ValueKind != JsonValueKind.Array || invalidos.GetArrayLength() == 0)
                throw objeto.Invalido("dadosInvalidos");

            var itens = new List<string>();
            foreach (var item in invalidos.EnumerateArray())
            {
                if (item.ValueKind != JsonValueKind.String)
                    throw objeto.Invalido("dadosInvalidos[]");
                string texto;
                try { texto = XmlConvert.VerifyXmlChars(item.GetString()); }
                catch (XmlException) { throw objeto.Invalido("dadosInvalidos[]"); }
                catch (InvalidOperationException) { throw objeto.Invalido("dadosInvalidos[]"); }
                if (texto.Length == 0) throw objeto.Invalido("dadosInvalidos[]");
                itens.Add(texto);
            }
            return (mensagem, itens);
        }
    }
}
