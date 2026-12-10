using System;
using System.Globalization;
using System.Linq;
using System.Net.Http;
#if INTEROP
using System.Runtime.InteropServices;
#endif
using System.Text.RegularExpressions;
using Newtonsoft.Json;
using Newtonsoft.Json.Linq;
using Unimake.Business.DFe.ConsumirServico.Contracts;
using Unimake.Business.DFe.ConsumirServico.Transport;
using Unimake.Business.DFe.Servicos;
using Unimake.Business.DFe.Utility;

namespace Unimake.Business.DFe.Lookup
{
    /// <summary>
    /// Consulta dados empresariais e inscrições estaduais disponíveis na API pública do CNPJ.ws.
    /// </summary>
#if INTEROP
    [ComVisible(false)]
#endif
    public sealed class ConsultaCnpjWs
    {
        private static readonly Regex FormatoCnpj = new Regex(@"\A[A-Z0-9]{12}[0-9]{2}\z", RegexOptions.CultureInvariant);
        private static readonly Regex FormatoIe = new Regex(@"\A[0-9]{2,14}\z", RegexOptions.CultureInvariant);
        private readonly Configuracao configuracao;

        /// <summary>Cria uma consulta com as opções de proxy e timeout informadas.</summary>
        /// <param name="configuracao">Opções de conexão. Quando omitidas, usa conexão direta.</param>
        public ConsultaCnpjWs(Configuracao configuracao = null) => this.configuracao = configuracao;

        /// <summary>Obtém o cadastro e as inscrições com situação explícita para o CNPJ.</summary>
        /// <param name="cnpj">CNPJ, com ou sem máscara.</param>
        /// <returns>Cadastro empresarial e inscrições com situação informada pelo provedor.</returns>
        public ResultadoConsultaCnpjWs Consultar(string cnpj)
        {
            var documento = Normalizar(cnpj);
            if (documento == null || !FormatoCnpj.IsMatch(documento))
            {
                throw new ArgumentException("Informe um CNPJ válido para consultar o CNPJ.ws.", nameof(cnpj));
            }

            var requisicao = new TransportRequest
            {
                Method = "GET",
                RequestUri = "https://publica.cnpj.ws/cnpj/" + documento,
                Timeout = configuracao?.TimeOutWebServiceConnect ?? 60000,
                UseProxy = configuracao?.HasProxy == true,
                ConfigureServicePointManager = false,
                AllowAutoRedirect = false,
                UseCookies = false,
                DisableAutomaticClientCertificateSelection = true
            };
            if (requisicao.UseProxy)
            {
                requisicao.Proxy = Proxy.DefinirServidor(configuracao.ProxyServer, configuracao.ProxyPort,
                    configuracao.ProxyAutoDetect, configuracao.ProxyUser, configuracao.ProxyPassword);
            }
            requisicao.Headers.Add("Accept", "application/json");

            try
            {
                using (var resposta = ApiTransportExecutorFactory.Create().Execute(requisicao))
                {
                    if ((int)resposta.StatusCode != 200)
                    {
                        var codigo = ((int)resposta.StatusCode).ToString(CultureInfo.InvariantCulture);
                        throw new PessoaLookupException("O CNPJ.ws retornou HTTP " + codigo + ".", codigo);
                    }

                    var corpo = resposta.HttpResponseMessage?.Content?.ReadAsStringAsync().GetAwaiter().GetResult();
                    return Interpretar(corpo, documento);
                }
            }
            catch (Exception ex) when (ex is HttpRequestException || ex is OperationCanceledException || ex is JsonException)
            {
                throw new PessoaLookupException("Não foi possível obter o cadastro no CNPJ.ws.", ex);
            }
        }

        private static ResultadoConsultaCnpjWs Interpretar(string corpo, string cnpj)
        {
            var json = string.IsNullOrWhiteSpace(corpo) ? null : JObject.Parse(corpo);
            var estabelecimento = json?["estabelecimento"] as JObject;
            if (Normalizar(Texto(estabelecimento, "cnpj")) != cnpj)
            {
                throw new PessoaLookupException("O CNPJ.ws não retornou dados do CNPJ consultado.");
            }

            var inscricoes = estabelecimento["inscricoes_estaduais"] as JArray ?? new JArray();
            var cidade = estabelecimento["cidade"] as JObject;
            return new ResultadoConsultaCnpjWs
            {
                Cadastro = new ResultadoPessoa
                {
                    Documento = cnpj,
                    Nome = Texto(json, "razao_social"),
                    NomeFantasia = Texto(estabelecimento, "nome_fantasia"),
                    SituacaoCadastral = Texto(estabelecimento, "situacao_cadastral"),
                    Endereco = new EnderecoPessoa
                    {
                        Logradouro = string.Join(" ", new[] { Texto(estabelecimento, "tipo_logradouro"), Texto(estabelecimento, "logradouro") }
                            .Where(valor => valor != null)),
                        Numero = Texto(estabelecimento, "numero"),
                        Complemento = Texto(estabelecimento, "complemento"),
                        Bairro = Texto(estabelecimento, "bairro"),
                        Cep = Texto(estabelecimento, "cep"),
                        Municipio = Texto(cidade, "nome"),
                        Uf = Texto(estabelecimento["estado"], "sigla"),
                        CodigoMunicipioIbge = int.TryParse(cidade?["ibge_id"]?.ToString(), out var ibge) ? ibge : 0,
                        Pais = Texto(estabelecimento["pais"], "nome")
                    }
                },
                CnaePrincipal = Texto(estabelecimento["atividade_principal"], "id"),
                InscricoesEstaduais = inscricoes.OfType<JObject>()
                    .Where(item => FormatoIe.IsMatch(Texto(item, "inscricao_estadual") ?? "") &&
                                   item["ativo"]?.Type == JTokenType.Boolean &&
                                   Texto(item["estado"], "sigla") != null)
                    .Select(item => new InscricaoEstadualInfo
                    {
                        InscricaoEstadual = Texto(item, "inscricao_estadual"),
                        Ativo = (bool)item["ativo"],
                        Uf = Texto(item["estado"], "sigla")
                    }).ToArray()
            };
        }

        private static string Texto(JToken objeto, string campo)
        {
            var valor = (objeto as JObject)?[campo];
            var texto = valor?.Type == JTokenType.String ? ((string)valor).Trim() : null;
            return string.IsNullOrEmpty(texto) ? null : texto;
        }

        private static string Normalizar(string cnpj) =>
            cnpj?.Trim().Replace(".", "").Replace("/", "").Replace("-", "").ToUpperInvariant();
    }
}
