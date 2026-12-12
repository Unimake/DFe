using System;
using System.Collections.Generic;
using System.Net;
using System.Xml;
using Unimake.Business.DFe.Servicos;
using Unimake.Business.DFe.Utility;
using ServicosAACBS = Unimake.Business.DFe.Servicos.AACBS;
using XmlAACBS = Unimake.Business.DFe.Xml.AACBS;

namespace TreinamentoDLL.AACBS
{
    // Exemplos independentes da tela: a DLL cuida de XML, OAuth e transporte JSON.
    internal static class ExemploAACBS
    {
        internal static Configuracao CriarConfiguracao(string clientID, string clientSecret, TipoAmbiente ambiente)
        {
            if (string.IsNullOrWhiteSpace(clientID) || string.IsNullOrWhiteSpace(clientSecret))
                throw new ArgumentException("Informe o Client ID e o Client Secret do AACBS.");

            return new Configuracao
            {
                TipoAmbiente = ValidarAmbiente(ambiente),
                HasProxy = false,
                ClientID = clientID,
                ClientSecret = clientSecret
            };
        }

        internal static TipoAmbiente ValidarAmbiente(TipoAmbiente ambiente)
        {
            if (ambiente != TipoAmbiente.Producao && ambiente != TipoAmbiente.Homologacao)
                throw new ArgumentException("Escolha Produção (1) ou Produção Restrita (Piloto) (2) no AACBS.");
            return ambiente;
        }

        // Opcional: as operações fiscais já autenticam quando necessário e reutilizam o cache da DLL.
        // Não exiba nem grave RetornoWSString/Result.AccessToken deste serviço.
        internal static ResumoAutenticacaoAACBS Autenticar(Configuracao configuracao, DiagnosticoAACBS diagnostico = null)
        {
            return ExecutarComDiagnostico(configuracao,
                () => new ServicosAACBS.Autenticar(new XmlAACBS.Autenticar(), configuracao),
                servico =>
                {
                    var retorno = servico.Result;
                    return new ResumoAutenticacaoAACBS(servico.HttpStatusCode,
                        SanitizarCodigoOAuth(retorno.Error),
                        string.IsNullOrEmpty(retorno.Error) &&
                        !string.IsNullOrWhiteSpace(retorno.AccessToken) &&
                        string.Equals(retorno.TokenType, "Bearer", StringComparison.OrdinalIgnoreCase));
                }, diagnostico, oauth: true);
        }

        internal static ResultadoAACBS<XmlAACBS.RetConsultarDebitos> ConsultarDebitos(string cnpj, Configuracao configuracao, DiagnosticoAACBS diagnostico = null)
        {
            var envio = new XmlAACBS.ConsultarDebitos { Cnpj = cnpj, UrlRetorno = string.Empty };
            // Abre uma solicitação; não retorna os débitos nesta chamada.
            return ExecutarComDiagnostico(configuracao, () => new ServicosAACBS.ConsultarDebitos(envio, configuracao),
                servico => new ResultadoAACBS<XmlAACBS.RetConsultarDebitos>(servico.Result, servico.RetornoWSString, servico.HttpStatusCode), diagnostico);
        }

        internal static ResultadoAACBS<XmlAACBS.RetConsultarCreditos> ConsultarCreditos(string cnpj, Configuracao configuracao, DiagnosticoAACBS diagnostico = null)
        {
            var envio = new XmlAACBS.ConsultarCreditos { Cnpj = cnpj, UrlRetorno = string.Empty };
            return ExecutarComDiagnostico(configuracao, () => new ServicosAACBS.ConsultarCreditos(envio, configuracao),
                servico => new ResultadoAACBS<XmlAACBS.RetConsultarCreditos>(servico.Result, servico.RetornoWSString, servico.HttpStatusCode), diagnostico);
        }

        internal static ResultadoAACBS<XmlAACBS.RetConsultarPagamentos> ConsultarPagamentos(string cnpj, Configuracao configuracao, DiagnosticoAACBS diagnostico = null)
        {
            var envio = new XmlAACBS.ConsultarPagamentos { Cnpj = cnpj, UrlRetorno = string.Empty };
            // Abre uma consulta de pagamentos; não efetua pagamento.
            return ExecutarComDiagnostico(configuracao, () => new ServicosAACBS.ConsultarPagamentos(envio, configuracao),
                servico => new ResultadoAACBS<XmlAACBS.RetConsultarPagamentos>(servico.Result, servico.RetornoWSString, servico.HttpStatusCode), diagnostico);
        }

        internal static ResultadoAACBS<XmlAACBS.RetConsultarRecolhimentos> ConsultarRecolhimentos(string cnpj, Configuracao configuracao, DiagnosticoAACBS diagnostico = null)
        {
            var envio = new XmlAACBS.ConsultarRecolhimentos { Cnpj = cnpj, UrlRetorno = string.Empty };
            // Os recolhimentos estarão no arquivo final do mesmo tíquete.
            return ExecutarComDiagnostico(configuracao, () => new ServicosAACBS.ConsultarRecolhimentos(envio, configuracao),
                servico => new ResultadoAACBS<XmlAACBS.RetConsultarRecolhimentos>(servico.Result, servico.RetornoWSString, servico.HttpStatusCode), diagnostico);
        }

        // RAD: a opção vale para todo o lote. No parcial, cada valor corresponde à chave na mesma posição.
        internal static ResultadoAACBS<XmlAACBS.RetGerarDarfAdquirente> GerarDarfAdquirente(
            string cnpj, IEnumerable<string> chaves, string opcaoPagamento,
            IEnumerable<decimal> valoresParciais, Configuracao configuracao, DiagnosticoAACBS diagnostico = null)
        {
            diagnostico?.Reiniciar();
            var envio = new XmlAACBS.GerarDarfAdquirente
            {
                Cnpj = cnpj,
                UrlRetorno = string.Empty,
                ChaveDFE = chaves == null ? null : new List<string>(chaves),
                OpcaoPagamento = opcaoPagamento,
                ValorDarfParcial = opcaoPagamento == "PAGAMENTO_PARCIAL" && valoresParciais != null
                    ? new List<decimal>(valoresParciais) : null
            };
            // Retorna o recibo com tíquete; o DARF será lido no arquivo final.
            return ExecutarComDiagnostico(configuracao, () => new ServicosAACBS.GerarDarfAdquirente(envio, configuracao),
                servico => new ResultadoAACBS<XmlAACBS.RetGerarDarfAdquirente>(servico.Result, servico.RetornoWSString, servico.HttpStatusCode), diagnostico);
        }

        // PCONT: o período pertence ao pedido e o valor parcial é escalar, não uma lista.
        internal static ResultadoAACBS<XmlAACBS.RetGerarDarfContribuinte> GerarDarfContribuinte(
            string cnpj, string pa, string opcaoPagamento, decimal? valorParcial, Configuracao configuracao, DiagnosticoAACBS diagnostico = null)
        {
            var envio = new XmlAACBS.GerarDarfContribuinte
            {
                Cnpj = cnpj,
                UrlRetorno = string.Empty,
                Pa = pa,
                OpcaoPagamento = opcaoPagamento,
                ValorDarfParcial = opcaoPagamento == "PAGAMENTO_PARCIAL" ? valorParcial : null
            };
            // HTTP 201 confirma somente a abertura, sem aguardar ou emitir novamente.
            return ExecutarComDiagnostico(configuracao, () => new ServicosAACBS.GerarDarfContribuinte(envio, configuracao),
                servico => new ResultadoAACBS<XmlAACBS.RetGerarDarfContribuinte>(servico.Result, servico.RetornoWSString, servico.HttpStatusCode), diagnostico);
        }

        internal static ResultadoAACBS<XmlAACBS.RetConsultarSituacaoSolicitacao> ConsultarSituacao(string tiquete, Configuracao configuracao, DiagnosticoAACBS diagnostico = null)
        {
            var envio = new XmlAACBS.ConsultarSituacaoSolicitacao { TiqueteSolicitacao = tiquete };
            // A aplicação decide quando consultar de novo; não há polling neste exemplo.
            return ExecutarComDiagnostico(configuracao, () => new ServicosAACBS.ConsultarSituacaoSolicitacao(envio, configuracao),
                servico => new ResultadoAACBS<XmlAACBS.RetConsultarSituacaoSolicitacao>(servico.Result, servico.RetornoWSString, servico.HttpStatusCode), diagnostico);
        }

        internal static ResultadoAACBS<XmlAACBS.RetConsultarLinkDownload> ConsultarLink(string tiquete, Configuracao configuracao, DiagnosticoAACBS diagnostico = null)
        {
            var envio = new XmlAACBS.ConsultarLinkDownload { TiqueteSolicitacao = tiquete };
            // Use após a situação CONCLUIDA.
            return ExecutarComDiagnostico(configuracao, () => new ServicosAACBS.ConsultarLinkDownload(envio, configuracao),
                servico => new ResultadoAACBS<XmlAACBS.RetConsultarLinkDownload>(servico.Result, servico.RetornoWSString, servico.HttpStatusCode), diagnostico);
        }

        internal static ResultadoAACBS<XmlAACBS.RetBaixarArquivoRetorno> BaixarArquivo(
            TipoConsultaAACBS tipo, string cnpj, string tiquete, string url, string expiraEm,
            TipoAmbiente ambiente, DiagnosticoAACBS diagnostico = null)
        {
            diagnostico?.Reiniciar();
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
            var configuracao = new Configuracao { TipoAmbiente = ValidarAmbiente(ambiente), HasProxy = false };
            // A URL assinada é suficiente; não encaminhe credenciais OAuth ao storage.
            return ExecutarComDiagnostico(configuracao, () => new ServicosAACBS.BaixarArquivoRetorno(envio, configuracao),
                servico => new ResultadoAACBS<XmlAACBS.RetBaixarArquivoRetorno>(servico.Result, servico.RetornoWSString, servico.HttpStatusCode), diagnostico);
        }

        private static TResult ExecutarComDiagnostico<TServico, TResult>(Configuracao configuracao,
            Func<TServico> criarServico, Func<TServico, TResult> lerRetorno, DiagnosticoAACBS diagnostico, bool oauth = false)
            where TServico : ServicosAACBS.ServicoBase
        {
            diagnostico?.Reiniciar();
            var coletaAnterior = configuracao?.ColetarTelemetriaDisponibilidade ?? false;
            var http = (HttpStatusCode)0;
            var canal = diagnostico == null ? null : new CanalObservacoesDisponibilidade(1);
            SessaoObservacaoDisponibilidade sessao = null;
            try
            {
                if (canal != null && configuracao != null)
                {
                    // Observa somente os requests desta operação, incluindo o OAuth auxiliar.
                    // Não executa sondas, repetições, I/O ou persistência de dados remotos.
                    configuracao.ColetarTelemetriaDisponibilidade = true;
                    sessao = canal.IniciarOperacao(configuracao, Guid.NewGuid(), Guid.NewGuid());
                }
                diagnostico?.MarcarEtapa(EtapaExecucaoAACBS.CriarServico);
                TResult resultado;
                XmlDocument retorno;
                using (var servico = criarServico())
                {
                    try
                    {
                        diagnostico?.MarcarEtapa(EtapaExecucaoAACBS.ExecutarServico);
                        servico.Executar();
                        diagnostico?.MarcarEtapa(EtapaExecucaoAACBS.LerRetorno);
                        resultado = lerRetorno(servico);
                        retorno = oauth ? null : servico.RetornoWSXML;
                    }
                    finally
                    {
                        // Captura inclusive falhas em Executar/Result, antes de liberar o serviço.
                        http = servico.HttpStatusCode;
                        diagnostico?.RegistrarHttp((int)http, oauth);
                    }
                }
                sessao?.Concluir(retorno, http);
                diagnostico?.LerObservacao(canal, falha: false);
                return resultado;
            }
            catch (Exception ex)
            {
                sessao?.Falhar(ex, http);
                diagnostico?.LerObservacao(canal, falha: true);
                var rejeicaoOAuth = ex as ServicosAACBS.AACBSAutenticacaoException;
                if (rejeicaoOAuth != null)
                    diagnostico?.RegistrarAutenticacao((int)rejeicaoOAuth.HttpStatusCode);
                throw; // Preserva a instância, o tipo e a pilha da exceção original.
            }
            finally
            {
                sessao?.Dispose();
                if (configuracao != null)
                    configuracao.ColetarTelemetriaDisponibilidade = coletaAnterior;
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

    internal enum EtapaExecucaoAACBS
    {
        Preparar,
        CriarServico,
        ExecutarServico,
        LerRetorno
    }

    // Contexto local e opcional do exemplo. Não retém serviço, configuração ou exceção.
    internal sealed class DiagnosticoAACBS
    {
        internal EtapaExecucaoAACBS Etapa { get; private set; }
        internal int? HttpFiscalDownload { get; private set; }
        internal int? HttpOAuth { get; private set; }
        internal bool FalhaNaAutenticacao { get; private set; }

        internal void Reiniciar()
        {
            Etapa = EtapaExecucaoAACBS.Preparar;
            HttpFiscalDownload = HttpOAuth = null;
            FalhaNaAutenticacao = false;
        }

        internal void MarcarEtapa(EtapaExecucaoAACBS etapa) => Etapa = etapa;

        internal void RegistrarHttp(int http, bool oauth)
        {
            if (http < 100 || http > 599) return; // Zero representa ausência, não resposta remota.
            if (oauth) HttpOAuth = http;
            else HttpFiscalDownload = http;
        }

        internal void RegistrarAutenticacao(int http)
        {
            FalhaNaAutenticacao = true;
            RegistrarHttp(http, oauth: true);
        }

        internal void LerObservacao(CanalObservacoesDisponibilidade canal, bool falha)
        {
            if (canal == null || !canal.TentarLer(out var observacao) || !observacao.TransporteObservado) return;
            if (observacao.Etapa == "Autenticacao")
            {
                if (falha) RegistrarAutenticacao(observacao.HttpStatusCode);
                else RegistrarHttp(observacao.HttpStatusCode, oauth: true);
            }
            else if (observacao.Etapa == "Servico")
                RegistrarHttp(observacao.HttpStatusCode, oauth: false);
        }

        internal string FormatarFalha(Exception excecao, bool abertura)
        {
            // Apenas tipo conhecido, código numérico e metadados desta tentativa.
            // Nunca leia Message/ToString/InnerException ou qualquer conteúdo remoto.
            var mensagem = "Não foi possível concluir a operação.";
            if (excecao is FormatException && (HttpFiscalDownload.HasValue || HttpOAuth.HasValue))
                mensagem = "A resposta recebida é incompatível com o contrato AACBS.";
            else if (excecao is Unimake.Exceptions.ValidarXMLException)
                mensagem = "Configuração ou XML de envio inválido. Confira os campos informados.";

            var etapa = "PREPARAR";
            switch (Etapa)
            {
                case EtapaExecucaoAACBS.CriarServico: etapa = "CRIAR_SERVICO"; break;
                case EtapaExecucaoAACBS.ExecutarServico: etapa = "EXECUTAR_SERVICO"; break;
                case EtapaExecucaoAACBS.LerRetorno: etapa = "LER_RETORNO"; break;
            }
            mensagem += Environment.NewLine + "Etapa local: " + etapa;
            if (excecao != null)
                mensagem += Environment.NewLine + "Código técnico: 0x" + excecao.HResult.ToString("X8");
            mensagem += Environment.NewLine + "HTTP fiscal/download: " + TextoHttp(HttpFiscalDownload);
            if (HttpOAuth.HasValue || FalhaNaAutenticacao)
                mensagem += Environment.NewLine + "HTTP OAuth: " + TextoHttp(HttpOAuth);
            if (HttpFiscalDownload == 502 || HttpOAuth == 502)
                mensagem += Environment.NewLine + "HTTP 502 (Bad Gateway): falha informada por um gateway; o status não identifica qual componente falhou.";

            mensagem += Environment.NewLine + "A etapa local não comprova envio nem processamento remoto. " +
                "Uma falha técnica não confirma credencial inválida. Nenhuma repetição automática foi realizada.";
            if (FalhaNaAutenticacao)
                mensagem += Environment.NewLine + "A falha ocorreu na autenticação OAuth, anterior à operação fiscal. Esse HTTP não é o HTTP fiscal.";
            else if (excecao is Unimake.Exceptions.ValidarXMLException || Etapa < EtapaExecucaoAACBS.ExecutarServico)
                mensagem += Environment.NewLine + "A falha ocorreu na preparação local; nenhum HTTP fiscal foi obtido nesta tentativa.";
            else if (abertura)
                mensagem += Environment.NewLine + "A abertura pode ter sido processada mesmo sem recibo. Reconcilie a tentativa antes de reenviar; um tíquete de outra solicitação não comprova seu resultado.";
            else
                mensagem += Environment.NewLine + "Preserve o tíquete e o contexto da solicitação para retomar.";
            return mensagem;
        }

        private static string TextoHttp(int? http) => http.HasValue ? http.Value.ToString() : "não disponível";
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
