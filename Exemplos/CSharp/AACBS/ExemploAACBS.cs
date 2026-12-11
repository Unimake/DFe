using System;
using System.Collections.Generic;
using System.Net;
using Unimake.Business.DFe.Servicos;
using ServicosAACBS = Unimake.Business.DFe.Servicos.AACBS;
using XmlAACBS = Unimake.Business.DFe.Xml.AACBS;

namespace TreinamentoDLL.AACBS
{
    // Exemplos independentes da tela: a DLL cuida de XML, OAuth e transporte JSON.
    internal static class ExemploAACBS
    {
        internal static Configuracao CriarConfiguracao(string clientID, string clientSecret)
        {
            if (string.IsNullOrWhiteSpace(clientID) || string.IsNullOrWhiteSpace(clientSecret))
                throw new ArgumentException("Informe o Client ID e o Client Secret do AACBS.");

            return new Configuracao
            {
                TipoAmbiente = TipoAmbiente.Producao, // Produção Beta; não há rota restrita qualificada neste exemplo.
                HasProxy = false,
                ClientID = clientID,
                ClientSecret = clientSecret
            };
        }

        // Opcional: as operações fiscais já autenticam quando necessário e reutilizam o cache da DLL.
        // Não exiba nem grave RetornoWSString/Result.AccessToken deste serviço.
        internal static ResumoAutenticacaoAACBS Autenticar(Configuracao configuracao)
        {
            using (var servico = new ServicosAACBS.Autenticar(new XmlAACBS.Autenticar(), configuracao))
            {
                servico.Executar();
                var retorno = servico.Result;
                return new ResumoAutenticacaoAACBS(servico.HttpStatusCode,
                    SanitizarCodigoOAuth(retorno.Error),
                    string.IsNullOrEmpty(retorno.Error) &&
                    !string.IsNullOrWhiteSpace(retorno.AccessToken) &&
                    string.Equals(retorno.TokenType, "Bearer", StringComparison.OrdinalIgnoreCase));
            }
        }

        internal static ResultadoAACBS<XmlAACBS.RetConsultarDebitos> ConsultarDebitos(string cnpj, Configuracao configuracao)
        {
            var envio = new XmlAACBS.ConsultarDebitos { Cnpj = cnpj, UrlRetorno = string.Empty };
            using (var servico = new ServicosAACBS.ConsultarDebitos(envio, configuracao))
            {
                servico.Executar(); // Abre uma solicitação; não retorna os débitos nesta chamada.
                return new ResultadoAACBS<XmlAACBS.RetConsultarDebitos>(servico.Result, servico.RetornoWSString, servico.HttpStatusCode);
            }
        }

        internal static ResultadoAACBS<XmlAACBS.RetConsultarCreditos> ConsultarCreditos(string cnpj, Configuracao configuracao)
        {
            var envio = new XmlAACBS.ConsultarCreditos { Cnpj = cnpj, UrlRetorno = string.Empty };
            using (var servico = new ServicosAACBS.ConsultarCreditos(envio, configuracao))
            {
                servico.Executar();
                return new ResultadoAACBS<XmlAACBS.RetConsultarCreditos>(servico.Result, servico.RetornoWSString, servico.HttpStatusCode);
            }
        }

        internal static ResultadoAACBS<XmlAACBS.RetConsultarPagamentos> ConsultarPagamentos(string cnpj, Configuracao configuracao)
        {
            var envio = new XmlAACBS.ConsultarPagamentos { Cnpj = cnpj, UrlRetorno = string.Empty };
            using (var servico = new ServicosAACBS.ConsultarPagamentos(envio, configuracao))
            {
                servico.Executar(); // Abre uma consulta de pagamentos; não efetua pagamento.
                return new ResultadoAACBS<XmlAACBS.RetConsultarPagamentos>(servico.Result, servico.RetornoWSString, servico.HttpStatusCode);
            }
        }

        internal static ResultadoAACBS<XmlAACBS.RetConsultarRecolhimentos> ConsultarRecolhimentos(string cnpj, Configuracao configuracao)
        {
            var envio = new XmlAACBS.ConsultarRecolhimentos { Cnpj = cnpj, UrlRetorno = string.Empty };
            using (var servico = new ServicosAACBS.ConsultarRecolhimentos(envio, configuracao))
            {
                servico.Executar(); // Os recolhimentos estarão no arquivo final do mesmo tíquete.
                return new ResultadoAACBS<XmlAACBS.RetConsultarRecolhimentos>(servico.Result, servico.RetornoWSString, servico.HttpStatusCode);
            }
        }

        // RAD: a opção vale para todo o lote. No parcial, cada valor corresponde à chave na mesma posição.
        internal static ResultadoAACBS<XmlAACBS.RetGerarDarfAdquirente> GerarDarfAdquirente(
            string cnpj, IEnumerable<string> chaves, string opcaoPagamento,
            IEnumerable<decimal> valoresParciais, Configuracao configuracao)
        {
            var envio = new XmlAACBS.GerarDarfAdquirente
            {
                Cnpj = cnpj,
                UrlRetorno = string.Empty,
                ChaveDFE = chaves == null ? null : new List<string>(chaves),
                OpcaoPagamento = opcaoPagamento,
                ValorDarfParcial = opcaoPagamento == "PAGAMENTO_PARCIAL" && valoresParciais != null
                    ? new List<decimal>(valoresParciais) : null
            };
            using (var servico = new ServicosAACBS.GerarDarfAdquirente(envio, configuracao))
            {
                servico.Executar(); // Retorna o recibo com tíquete; o DARF será lido no arquivo final.
                return new ResultadoAACBS<XmlAACBS.RetGerarDarfAdquirente>(servico.Result, servico.RetornoWSString, servico.HttpStatusCode);
            }
        }

        // PCONT: o período pertence ao pedido e o valor parcial é escalar, não uma lista.
        internal static ResultadoAACBS<XmlAACBS.RetGerarDarfContribuinte> GerarDarfContribuinte(
            string cnpj, string pa, string opcaoPagamento, decimal? valorParcial, Configuracao configuracao)
        {
            var envio = new XmlAACBS.GerarDarfContribuinte
            {
                Cnpj = cnpj,
                UrlRetorno = string.Empty,
                Pa = pa,
                OpcaoPagamento = opcaoPagamento,
                ValorDarfParcial = opcaoPagamento == "PAGAMENTO_PARCIAL" ? valorParcial : null
            };
            using (var servico = new ServicosAACBS.GerarDarfContribuinte(envio, configuracao))
            {
                servico.Executar(); // HTTP 201 confirma somente a abertura, sem aguardar ou emitir novamente.
                return new ResultadoAACBS<XmlAACBS.RetGerarDarfContribuinte>(servico.Result, servico.RetornoWSString, servico.HttpStatusCode);
            }
        }

        internal static ResultadoAACBS<XmlAACBS.RetConsultarSituacaoSolicitacao> ConsultarSituacao(string tiquete, Configuracao configuracao)
        {
            var envio = new XmlAACBS.ConsultarSituacaoSolicitacao { TiqueteSolicitacao = tiquete };
            using (var servico = new ServicosAACBS.ConsultarSituacaoSolicitacao(envio, configuracao))
            {
                servico.Executar(); // A aplicação decide quando consultar de novo; não há polling neste exemplo.
                return new ResultadoAACBS<XmlAACBS.RetConsultarSituacaoSolicitacao>(servico.Result, servico.RetornoWSString, servico.HttpStatusCode);
            }
        }

        internal static ResultadoAACBS<XmlAACBS.RetConsultarLinkDownload> ConsultarLink(string tiquete, Configuracao configuracao)
        {
            var envio = new XmlAACBS.ConsultarLinkDownload { TiqueteSolicitacao = tiquete };
            using (var servico = new ServicosAACBS.ConsultarLinkDownload(envio, configuracao))
            {
                servico.Executar(); // Use após a situação CONCLUIDA.
                return new ResultadoAACBS<XmlAACBS.RetConsultarLinkDownload>(servico.Result, servico.RetornoWSString, servico.HttpStatusCode);
            }
        }

        internal static ResultadoAACBS<XmlAACBS.RetBaixarArquivoRetorno> BaixarArquivo(
            TipoConsultaAACBS tipo, string cnpj, string tiquete, string url, string expiraEm)
        {
            if (tipo != TipoConsultaAACBS.Debitos && tipo != TipoConsultaAACBS.Creditos &&
                tipo != TipoConsultaAACBS.Pagamentos && tipo != TipoConsultaAACBS.Recolhimentos &&
                tipo != TipoConsultaAACBS.DarfAdquirente && tipo != TipoConsultaAACBS.DarfContribuinte)
                throw new ArgumentException("Escolha débitos, créditos, pagamentos, recolhimentos, DARF RAD ou DARF PCONT.");

            var envio = new XmlAACBS.BaixarArquivoRetorno
            {
                TipoConsulta = tipo,
                Cnpj = cnpj,
                TiqueteSolicitacao = tiquete,
                UrlAssinada = url, // Preserve o endereço completo, incluindo a query assinada.
                // Opcional. Se o link informou a expiração, copie-a sem inventar uma data.
                UrlAssinadaExpiraEmField = string.IsNullOrWhiteSpace(expiraEm) ? null : expiraEm
            };
            var configuracao = new Configuracao { TipoAmbiente = TipoAmbiente.Producao, HasProxy = false };
            using (var servico = new ServicosAACBS.BaixarArquivoRetorno(envio, configuracao))
            {
                servico.Executar(); // A URL assinada é suficiente; não encaminhe credenciais OAuth ao storage.
                return new ResultadoAACBS<XmlAACBS.RetBaixarArquivoRetorno>(servico.Result, servico.RetornoWSString, servico.HttpStatusCode);
            }
        }

        private static string SanitizarCodigoOAuth(string codigo)
        {
            switch (codigo)
            {
                case "invalid_request":
                case "invalid_client":
                case "invalid_grant":
                case "unauthorized_client":
                case "unsupported_grant_type":
                case "invalid_scope":
                    return codigo;
                default:
                    return null;
            }
        }
    }

    internal sealed class ResultadoAACBS<T>
    {
        internal T Result { get; }
        internal string Xml { get; }
        internal HttpStatusCode HttpStatusCode { get; }

        internal ResultadoAACBS(T result, string xml, HttpStatusCode httpStatusCode)
        {
            Result = result;
            Xml = xml;
            HttpStatusCode = httpStatusCode;
        }
    }

    internal sealed class ResumoAutenticacaoAACBS
    {
        internal HttpStatusCode HttpStatusCode { get; }
        internal string CodigoOAuth { get; }
        internal bool TokenDisponivel { get; }

        internal ResumoAutenticacaoAACBS(HttpStatusCode httpStatusCode, string codigoOAuth, bool tokenDisponivel)
        {
            HttpStatusCode = httpStatusCode;
            CodigoOAuth = codigoOAuth;
            TokenDisponivel = tokenDisponivel;
        }
    }
}
