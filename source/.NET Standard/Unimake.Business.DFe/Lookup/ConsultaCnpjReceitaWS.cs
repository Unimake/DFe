using System;
using System.Globalization;
using System.Linq;
using System.Net;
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
    /// Consulta dados cadastrais federais de um CNPJ na API pública da ReceitaWS.
    /// </summary>
#if INTEROP
    [ComVisible(false)]
#endif
    public sealed class ConsultaCnpjReceitaWS
    {
        private const string Url = "https://receitaws.com.br/v1/cnpj/";
        private static readonly Regex FormatoCnpj = new Regex(@"\A[A-Z0-9]{12}[0-9]{2}\z", RegexOptions.CultureInvariant);
        private static readonly JsonSerializerSettings ConfiguracaoJson = new JsonSerializerSettings
        {
            DateParseHandling = DateParseHandling.None
        };

        private readonly IApiTransportExecutor transporte;
        private readonly IWebProxy proxy;
        private readonly bool usarProxy;
        private readonly int timeout;

        /// <summary>
        /// Cria uma consulta à ReceitaWS com as opções de conexão informadas.
        /// </summary>
        /// <param name="configuracao">Configuração de proxy e timeout. Quando omitida, usa conexão direta com timeout de 60 segundos.</param>
        public ConsultaCnpjReceitaWS(Configuracao configuracao = null)
            : this(new ApiTransportExecutor(), configuracao)
        {
        }

        internal ConsultaCnpjReceitaWS(IApiTransportExecutor transporte, Configuracao configuracao = null)
        {
            this.transporte = transporte;
            timeout = configuracao?.TimeOutWebServiceConnect ?? 60000;
            usarProxy = configuracao?.HasProxy == true;
            if (usarProxy)
            {
                proxy = Proxy.DefinirServidor(configuracao.ProxyServer, configuracao.ProxyPort,
                    configuracao.ProxyAutoDetect, configuracao.ProxyUser, configuracao.ProxyPassword);
            }
        }

        /// <summary>
        /// Consulta os dados que a ReceitaWS possui em cache para o CNPJ informado.
        /// </summary>
        /// <param name="cnpj">CNPJ numérico ou alfanumérico, com ou sem máscara.</param>
        /// <returns>Dados disponíveis na resposta da ReceitaWS.</returns>
        /// <exception cref="ArgumentException">O CNPJ tem formato inválido.</exception>
        /// <exception cref="PessoaLookupException">Falha de conexão, resposta inválida ou consulta recusada pela ReceitaWS.</exception>
        public ResultadoConsultaCnpjReceitaWS Consultar(string cnpj)
        {
            var documento = NormalizarCnpj(cnpj);
            if (documento == null || !FormatoCnpj.IsMatch(documento))
            {
                throw new ArgumentException("Informe um CNPJ com 12 caracteres alfanuméricos e dois dígitos verificadores.", nameof(cnpj));
            }

            var requisicao = new TransportRequest
            {
                Method = "GET",
                RequestUri = Url + documento,
                Timeout = timeout,
                Proxy = proxy,
                UseProxy = usarProxy,
                ConfigureServicePointManager = false,
                AllowAutoRedirect = false,
                UseCookies = false,
                DisableAutomaticClientCertificateSelection = true
            };
            requisicao.Headers.Add("Accept", "application/json");

            try
            {
                using (var resposta = transporte.Execute(requisicao))
                {
                    ValidarStatusHttp(resposta.StatusCode);
                    var corpo = resposta.HttpResponseMessage?.Content?.ReadAsStringAsync().GetAwaiter().GetResult();
                    return InterpretarResposta(corpo, documento);
                }
            }
            catch (OperationCanceledException ex)
            {
                throw new PessoaLookupException("Tempo limite excedido na consulta à ReceitaWS.", ex);
            }
            catch (HttpRequestException ex)
            {
                throw new PessoaLookupException("Falha de comunicação com a ReceitaWS.", ex);
            }
            catch (JsonException ex)
            {
                throw new PessoaLookupException("Não foi possível interpretar o JSON da ReceitaWS.", ex);
            }
        }

        private static void ValidarStatusHttp(HttpStatusCode status)
        {
            var codigo = (int)status;
            if (codigo >= 200 && codigo < 300)
            {
                return;
            }

            var mensagem = "A ReceitaWS retornou HTTP " + codigo + ".";
            switch (codigo)
            {
                case 429:
                    mensagem = "Limite de consultas da API pública da ReceitaWS atingido (HTTP 429).";
                    break;
                case 504:
                    mensagem = "A ReceitaWS não disponibilizou os dados no tempo previsto (HTTP 504).";
                    break;
            }

            throw new PessoaLookupException(mensagem, codigo.ToString(CultureInfo.InvariantCulture));
        }

        private static ResultadoConsultaCnpjReceitaWS InterpretarResposta(string corpo, string documento)
        {
            var json = string.IsNullOrWhiteSpace(corpo)
                ? null
                : JsonConvert.DeserializeObject<JObject>(corpo, ConfiguracaoJson);
            var status = LerTexto(json, "status");
            if (string.Equals(status, "ERROR", StringComparison.OrdinalIgnoreCase))
            {
                var mensagem = LerTexto(json, "message");
                throw new PessoaLookupException(mensagem ?? "A ReceitaWS recusou a consulta.", status);
            }

            if (!string.Equals(status, "OK", StringComparison.OrdinalIgnoreCase) ||
                NormalizarCnpj(LerTexto(json, "cnpj")) != documento)
            {
                throw new PessoaLookupException("A ReceitaWS não retornou um cadastro válido para o CNPJ consultado.");
            }

            var cnae = LerTexto((json["atividade_principal"] as JArray)?.First, "code");
            return new ResultadoConsultaCnpjReceitaWS
            {
                Cnpj = documento,
                RazaoSocial = LerTexto(json, "nome"),
                NomeFantasia = LerTexto(json, "fantasia"),
                SituacaoCadastralFederal = LerTexto(json, "situacao"),
                CnaePrincipal = SomenteDigitos(cnae),
                Endereco = MapearEndereco(json),
                UltimaAtualizacao = DateTimeOffset.TryParse(LerTexto(json, "ultima_atualizacao"),
                    CultureInfo.InvariantCulture, DateTimeStyles.AssumeUniversal, out var atualizacao)
                    ? atualizacao
                    : (DateTimeOffset?)null
            };
        }

        private static EnderecoPessoa MapearEndereco(JObject json)
        {
            var campos = new[] { "logradouro", "numero", "complemento", "bairro", "cep", "municipio", "uf" };
            if (!campos.Any(campo => LerTexto(json, campo) != null))
            {
                return null;
            }

            return new EnderecoPessoa
            {
                Logradouro = LerTexto(json, "logradouro"),
                Numero = LerTexto(json, "numero"),
                Complemento = LerTexto(json, "complemento"),
                Bairro = LerTexto(json, "bairro"),
                Cep = SomenteDigitos(LerTexto(json, "cep")),
                Municipio = LerTexto(json, "municipio"),
                Uf = LerTexto(json, "uf")?.ToUpperInvariant(),
                Pais = null
            };
        }

        private static string LerTexto(JToken objeto, string campo)
        {
            var valor = (objeto as JObject)?[campo];
            var texto = valor?.Type == JTokenType.String ? ((string)valor).Trim() : null;
            return string.IsNullOrEmpty(texto) ? null : texto;
        }

        private static string NormalizarCnpj(string cnpj) =>
            cnpj?.Trim().Replace(".", "").Replace("/", "").Replace("-", "").ToUpperInvariant();

        private static string SomenteDigitos(string valor)
        {
            var digitos = valor == null ? null : new string(valor.Where(c => c >= '0' && c <= '9').ToArray());
            return string.IsNullOrEmpty(digitos) ? null : digitos;
        }
    }
}
