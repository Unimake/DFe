using System;
using System.Globalization;
using System.IO;
using System.Linq;
using System.Text;
using System.Text.RegularExpressions;
using System.Threading.Tasks;
using System.Windows.Forms;
using TreinamentoDLL.AACBS;
using Unimake.Business.DFe.Servicos;
using Unimake.Business.DFe.Servicos.AACBS;

namespace TreinamentoDLL
{
    public partial class FormTestes
    {
        private string ultimoXmlAACBS;
        private bool executandoAACBS;

        private TipoAmbiente AmbienteSelecionadoAACBS() =>
            cmbAACBSAmbiente.SelectedIndex == 0 ? TipoAmbiente.Producao :
            cmbAACBSAmbiente.SelectedIndex == 1 ? TipoAmbiente.Homologacao :
            throw new AACBSEntradaException("Escolha o ambiente AACBS.");

        private void AACBSAmbienteAlterado(object sender, EventArgs e)
        {
            // O ambiente integra o contexto do tíquete e da URL assinada.
            txtAACBSTiquete.Clear();
            AACBSContextoAlterado(sender, e);
            ultimoXmlAACBS = null;
            txtAACBSRetorno.Clear();
            btnAACBSSalvarRetorno.Enabled = false;
        }

        private void AACBSContextoAlterado(object sender, EventArgs e)
        {
            // Um link só pode ser usado com o tíquete, a base e a família de sua origem.
            txtAACBSUrlAssinada.Clear();
            txtAACBSExpiracao.Clear();
        }

        private async void BtnAACBSAutenticar_Click(object sender, EventArgs e)
        {
            var ambiente = AmbienteSelecionadoAACBS();
            var id = txtAACBSClientID.Text;
            var segredo = txtAACBSClientSecret.Text;
            await ExecutarAACBS(
                diagnostico => ExemploAACBS.Autenticar(ExemploAACBS.CriarConfiguracao(id, segredo, ambiente), diagnostico),
                retorno => txtAACBSRetorno.Text = (retorno.HttpStatusCode == 0
                    ? "Token reutilizado do cache; nenhuma chamada HTTP."
                    : "Autenticação: HTTP " + (int)retorno.HttpStatusCode) +
                    Environment.NewLine + "Código OAuth: " + (retorno.CodigoOAuth ?? "não informado/reconhecido") +
                    Environment.NewLine + "Token utilizável: " + (retorno.TokenDisponivel ? "sim" : "não") +
                    Environment.NewLine + "O token não é exibido nem salvo. Não é necessário clicar aqui antes das consultas.");
        }

        private async void BtnAACBSConsultarDebitos_Click(object sender, EventArgs e)
        {
            var ambiente = AmbienteSelecionadoAACBS();
            var id = txtAACBSClientID.Text;
            var segredo = txtAACBSClientSecret.Text;
            var cnpj = txtAACBSCnpjBase.Text;
            PrepararAberturaAACBS(TipoConsultaAACBS.Debitos);
            await ExecutarAACBS(
                diagnostico => ExemploAACBS.ConsultarDebitos(cnpj, ExemploAACBS.CriarConfiguracao(id, segredo, ambiente), diagnostico),
                retorno =>
                {
                    RegistrarAberturaAACBS(retorno.Result.TiqueteSolicitacao, TipoConsultaAACBS.Debitos);
                    ExibirRetornoAACBS(retorno, "Abertura de débitos. Guarde o tíquete e a base da matriz antes de abrir outra solicitação.");
                }, abertura: true);
        }

        private async void BtnAACBSConsultarCreditos_Click(object sender, EventArgs e)
        {
            var ambiente = AmbienteSelecionadoAACBS();
            var id = txtAACBSClientID.Text;
            var segredo = txtAACBSClientSecret.Text;
            var cnpj = txtAACBSCnpjBase.Text;
            PrepararAberturaAACBS(TipoConsultaAACBS.Creditos);
            await ExecutarAACBS(
                diagnostico => ExemploAACBS.ConsultarCreditos(cnpj, ExemploAACBS.CriarConfiguracao(id, segredo, ambiente), diagnostico),
                retorno =>
                {
                    RegistrarAberturaAACBS(retorno.Result.TiqueteSolicitacao, TipoConsultaAACBS.Creditos);
                    ExibirRetornoAACBS(retorno, "Abertura de créditos. Guarde o tíquete e a base da matriz antes de abrir outra solicitação.");
                }, abertura: true);
        }

        private async void BtnAACBSConsultarPagamentos_Click(object sender, EventArgs e)
        {
            var ambiente = AmbienteSelecionadoAACBS();
            var id = txtAACBSClientID.Text;
            var segredo = txtAACBSClientSecret.Text;
            var cnpj = txtAACBSCnpjBase.Text;
            PrepararAberturaAACBS(TipoConsultaAACBS.Pagamentos);
            await ExecutarAACBS(
                diagnostico => ExemploAACBS.ConsultarPagamentos(cnpj, ExemploAACBS.CriarConfiguracao(id, segredo, ambiente), diagnostico),
                retorno =>
                {
                    RegistrarAberturaAACBS(retorno.Result.TiqueteSolicitacao, TipoConsultaAACBS.Pagamentos);
                    ExibirRetornoAACBS(retorno, "Abertura da consulta de pagamentos. Guarde o tíquete e a base da matriz. Esta consulta não efetua pagamento.");
                }, abertura: true);
        }

        private async void BtnAACBSConsultarRecolhimentos_Click(object sender, EventArgs e)
        {
            var ambiente = AmbienteSelecionadoAACBS();
            var id = txtAACBSClientID.Text;
            var segredo = txtAACBSClientSecret.Text;
            var cnpj = txtAACBSCnpjBase.Text;
            PrepararAberturaAACBS(TipoConsultaAACBS.Recolhimentos);
            await ExecutarAACBS(
                diagnostico => ExemploAACBS.ConsultarRecolhimentos(cnpj, ExemploAACBS.CriarConfiguracao(id, segredo, ambiente), diagnostico),
                retorno =>
                {
                    RegistrarAberturaAACBS(retorno.Result.TiqueteSolicitacao, TipoConsultaAACBS.Recolhimentos);
                    ExibirRetornoAACBS(retorno, "Abertura da consulta de recolhimentos. Guarde o tíquete e a base da matriz antes de abrir outra solicitação.");
                }, abertura: true);
        }

        private async void BtnAACBSGerarDarfAdquirente_Click(object sender, EventArgs e)
        {
            if (executandoAACBS) return;
            var ambiente = AmbienteSelecionadoAACBS();
            var id = txtAACBSClientID.Text;
            var segredo = txtAACBSClientSecret.Text;
            var cnpj = txtAACBSCnpjBase.Text;
            var chaves = txtAACBSChavesDFE.Text;
            var valores = txtAACBSValoresParciais.Text;
            var parcial = cmbAACBSOpcaoPagamento.SelectedIndex == 1;
            if (!ConfirmarAberturaDarfAACBS("RAD — adquirente", cnpj, parcial)) return;
            PrepararAberturaAACBS(TipoConsultaAACBS.DarfAdquirente);
            await ExecutarAACBS(
                diagnostico => ExemploAACBS.GerarDarfAdquirente(cnpj, LerLinhasAACBS(chaves),
                    parcial ? "PAGAMENTO_PARCIAL" : "PAGAMENTO_TOTAL",
                    parcial ? LerLinhasAACBS(valores).Select(LerValorParcialAACBS) : null,
                    ExemploAACBS.CriarConfiguracao(id, segredo, ambiente), diagnostico),
                retorno =>
                {
                    RegistrarAberturaAACBS(retorno.Result.TiqueteSolicitacao, TipoConsultaAACBS.DarfAdquirente);
                    ExibirRetornoAACBS(retorno,
                        "Abertura RAD. HTTP 201 e tíquete confirmam somente a solicitação. Guarde o recibo e acompanhe este tíquete.");
                }, abertura: true);
        }

        private async void BtnAACBSGerarDarfContribuinte_Click(object sender, EventArgs e)
        {
            if (executandoAACBS) return;
            var ambiente = AmbienteSelecionadoAACBS();
            var id = txtAACBSClientID.Text;
            var segredo = txtAACBSClientSecret.Text;
            var cnpj = txtAACBSCnpjBase.Text;
            var pa = txtAACBSPa.Text;
            var valor = txtAACBSValorParcial.Text;
            var parcial = cmbAACBSOpcaoPagamento.SelectedIndex == 1;
            if (!ConfirmarAberturaDarfAACBS("PCONT — contribuinte; PA " + pa, cnpj, parcial)) return;
            PrepararAberturaAACBS(TipoConsultaAACBS.DarfContribuinte);
            await ExecutarAACBS(
                diagnostico => ExemploAACBS.GerarDarfContribuinte(cnpj, pa,
                    parcial ? "PAGAMENTO_PARCIAL" : "PAGAMENTO_TOTAL",
                    parcial ? (decimal?)LerValorParcialAACBS(valor) : null,
                    ExemploAACBS.CriarConfiguracao(id, segredo, ambiente), diagnostico),
                retorno =>
                {
                    RegistrarAberturaAACBS(retorno.Result.TiqueteSolicitacao, TipoConsultaAACBS.DarfContribuinte);
                    ExibirRetornoAACBS(retorno,
                        "Abertura PCONT. HTTP 201 e tíquete confirmam somente a solicitação. Guarde o recibo e acompanhe este tíquete.");
                }, abertura: true);
        }

        private bool ConfirmarAberturaDarfAACBS(string familia, string cnpj, bool parcial) =>
            MessageBox.Show(this, familia + Environment.NewLine + "CNPJ base: " + cnpj +
                Environment.NewLine + "Opção: " + (parcial ? "PAGAMENTO_PARCIAL" : "PAGAMENTO_TOTAL") +
                Environment.NewLine + Environment.NewLine +
                "Confira os parâmetros informados na aba. Deseja abrir esta solicitação de DARF em " +
                cmbAACBSAmbiente.Text + "?",
                "AACBS — confirmar abertura de DARF", MessageBoxButtons.YesNo, MessageBoxIcon.Question,
                MessageBoxDefaultButton.Button2) == DialogResult.Yes;

        private static string[] LerLinhasAACBS(string texto) =>
            (texto ?? string.Empty).Replace("\r\n", "\n").Replace('\r', '\n').TrimEnd('\n').Split('\n');

        private static decimal LerValorParcialAACBS(string texto)
        {
            // Não aceite separador de milhar, vírgula, expoente ou arredondamento silencioso de casas extras.
            var valor = (texto ?? string.Empty).Trim();
            if (!Regex.IsMatch(valor, @"\A[0-9]+(?:\.[0-9]{1,2})?\z") ||
                !decimal.TryParse(valor, NumberStyles.AllowDecimalPoint, CultureInfo.InvariantCulture, out var numero))
                throw new AACBSEntradaException("Informe cada valor parcial com ponto decimal e até duas casas, sem separador de milhar. Não deixe linhas vazias entre valores.");
            return numero;
        }

        private sealed class AACBSEntradaException : ArgumentException
        {
            internal AACBSEntradaException(string mensagem) : base(mensagem) { }
        }

        private async void BtnAACBSConsultarSituacao_Click(object sender, EventArgs e)
        {
            var ambiente = AmbienteSelecionadoAACBS();
            var id = txtAACBSClientID.Text;
            var segredo = txtAACBSClientSecret.Text;
            var tiquete = txtAACBSTiquete.Text;
            await ExecutarAACBS(
                diagnostico => ExemploAACBS.ConsultarSituacao(tiquete, ExemploAACBS.CriarConfiguracao(id, segredo, ambiente), diagnostico),
                retorno => ExibirRetornoAACBS(retorno,
                    "Situação: " + retorno.Result.Situacao + ". Consulte o link quando a situação for Concluida."));
        }

        private async void BtnAACBSConsultarLink_Click(object sender, EventArgs e)
        {
            var ambiente = AmbienteSelecionadoAACBS();
            var id = txtAACBSClientID.Text;
            var segredo = txtAACBSClientSecret.Text;
            var tiquete = txtAACBSTiquete.Text;
            // Não reaproveite silenciosamente o link anterior se esta consulta falhar.
            txtAACBSUrlAssinada.Clear();
            txtAACBSExpiracao.Clear();
            await ExecutarAACBS(
                diagnostico => ExemploAACBS.ConsultarLink(tiquete, ExemploAACBS.CriarConfiguracao(id, segredo, ambiente), diagnostico),
                retorno =>
                {
                    txtAACBSUrlAssinada.Text = retorno.Result.UrlAssinada ?? string.Empty;
                    txtAACBSExpiracao.Text = retorno.Result.UrlAssinadaExpiraEmField ?? string.Empty;
                    ExibirRetornoAACBS(retorno, "Link e expiração copiados para o download. A URL assinada é sensível.");
                });
        }

        private async void BtnAACBSBaixarArquivo_Click(object sender, EventArgs e)
        {
            var ambiente = AmbienteSelecionadoAACBS();
            var tipo = TipoConsultaSelecionadoAACBS();
            var cnpj = txtAACBSCnpjBase.Text;
            var tiquete = txtAACBSTiquete.Text;
            var url = txtAACBSUrlAssinada.Text;
            var expiraEm = txtAACBSExpiracao.Text;
            await ExecutarAACBS(
                diagnostico => ExemploAACBS.BaixarArquivo(tipo, cnpj, tiquete, url, expiraEm, ambiente, diagnostico),
                retorno => ExibirRetornoAACBS(retorno,
                    tipo == TipoConsultaAACBS.DarfAdquirente || tipo == TipoConsultaAACBS.DarfContribuinte
                        ? "Arquivo final DARF. Confira cdRetorno e os grupos presentes; HTTP 200 sozinho não confirma geração. O exemplo não baixa PDF nem efetua pagamento."
                        : "Arquivo convertido pela DLL para XML. Uma lista vazia pode ser um retorno válido de consulta incremental."));
        }

        private TipoConsultaAACBS TipoConsultaSelecionadoAACBS()
        {
            switch (cmbAACBSTipoConsulta.SelectedIndex)
            {
                case 0: return TipoConsultaAACBS.Debitos;
                case 1: return TipoConsultaAACBS.Creditos;
                case 2: return TipoConsultaAACBS.Pagamentos;
                case 3: return TipoConsultaAACBS.Recolhimentos;
                case 4: return TipoConsultaAACBS.DarfAdquirente;
                case 5: return TipoConsultaAACBS.DarfContribuinte;
                default: throw new InvalidOperationException("Escolha a família da solicitação.");
            }
        }

        private void PrepararAberturaAACBS(TipoConsultaAACBS tipo)
        {
            // O tíquete de uma abertura anterior não identifica uma nova tentativa que falhou.
            txtAACBSTiquete.Clear();
            switch (tipo)
            {
                case TipoConsultaAACBS.Debitos: cmbAACBSTipoConsulta.SelectedIndex = 0; break;
                case TipoConsultaAACBS.Creditos: cmbAACBSTipoConsulta.SelectedIndex = 1; break;
                case TipoConsultaAACBS.Pagamentos: cmbAACBSTipoConsulta.SelectedIndex = 2; break;
                case TipoConsultaAACBS.Recolhimentos: cmbAACBSTipoConsulta.SelectedIndex = 3; break;
                case TipoConsultaAACBS.DarfAdquirente: cmbAACBSTipoConsulta.SelectedIndex = 4; break;
                case TipoConsultaAACBS.DarfContribuinte: cmbAACBSTipoConsulta.SelectedIndex = 5; break;
            }
            txtAACBSUrlAssinada.Clear();
            txtAACBSExpiracao.Clear();
        }

        private void RegistrarAberturaAACBS(string tiquete, TipoConsultaAACBS tipo)
        {
            if (string.IsNullOrEmpty(tiquete)) return; // Erro de negócio continua visível no XML.
            PrepararAberturaAACBS(tipo);
            txtAACBSTiquete.Text = tiquete;
            txtAACBSUrlAssinada.Clear();
            txtAACBSExpiracao.Clear();
        }

        private void ExibirRetornoAACBS<T>(ResultadoAACBS<T> retorno, string orientacao)
        {
            ultimoXmlAACBS = retorno.Xml;
            txtAACBSRetorno.Text = "HTTP fiscal/download: " + (int)retorno.HttpStatusCode + Environment.NewLine +
                orientacao + Environment.NewLine + Environment.NewLine + retorno.Xml;
        }

        // Cada clique executa somente o serviço escolhido. A tela não consulta situação em loop.
        private async Task ExecutarAACBS<T>(Func<DiagnosticoAACBS, T> executar, Action<T> exibir, bool abertura = false)
        {
            if (executandoAACBS) return;
            executandoAACBS = true;
            ultimoXmlAACBS = null;
            txtAACBSRetorno.Text = "Executando a operação solicitada...";
            AlterarControlesAACBS(false);
            var diagnostico = new DiagnosticoAACBS(); // Nunca reutilize o HTTP de outro clique.
            try
            {
                var retorno = await Task.Run(() => executar(diagnostico));
                if (!IsDisposed && !Disposing) exibir(retorno);
            }
            catch (AACBSAutenticacaoException ex)
            {
                if (!IsDisposed && !Disposing)
                    txtAACBSRetorno.Text = diagnostico.FormatarFalha(ex, abertura) +
                        Environment.NewLine + "Código OAuth: " + (ex.CodigoOAuth ?? "não informado/reconhecido") +
                        Environment.NewLine + "A operação fiscal não foi enviada.";
            }
            catch (AACBSEntradaException ex)
            {
                if (!IsDisposed && !Disposing) txtAACBSRetorno.Text = ex.Message + Environment.NewLine + "Nenhuma solicitação foi enviada.";
            }
            catch (Exception ex)
            {
                // Não use ex.ToString(): exceções técnicas podem conter URLs assinadas ou dados remotos.
                if (!IsDisposed && !Disposing)
                    txtAACBSRetorno.Text = diagnostico.FormatarFalha(ex, abertura);
            }
            finally
            {
                executandoAACBS = false;
                if (!IsDisposed && !Disposing) AlterarControlesAACBS(true);
            }
        }

        private void AlterarControlesAACBS(bool habilitar)
        {
            cmbAACBSAmbiente.Enabled = habilitar;
            txtAACBSClientID.Enabled = txtAACBSClientSecret.Enabled = txtAACBSCnpjBase.Enabled = habilitar;
            txtAACBSTiquete.Enabled = cmbAACBSTipoConsulta.Enabled = habilitar;
            txtAACBSUrlAssinada.Enabled = txtAACBSExpiracao.Enabled = habilitar;
            btnAACBSAutenticar.Enabled = btnAACBSConsultarDebitos.Enabled = btnAACBSConsultarCreditos.Enabled = habilitar;
            btnAACBSConsultarPagamentos.Enabled = btnAACBSConsultarRecolhimentos.Enabled = habilitar;
            btnAACBSConsultarSituacao.Enabled = btnAACBSConsultarLink.Enabled = btnAACBSBaixarArquivo.Enabled = habilitar;
            cmbAACBSOpcaoPagamento.Enabled = txtAACBSChavesDFE.Enabled = txtAACBSPa.Enabled = habilitar;
            btnAACBSGerarDarfAdquirente.Enabled = btnAACBSGerarDarfContribuinte.Enabled = habilitar;
            AtualizarCamposParciaisAACBS(habilitar);
            btnAACBSSalvarRetorno.Enabled = habilitar && !string.IsNullOrEmpty(ultimoXmlAACBS);
        }

        private void AACBSOpcaoPagamentoAlterada(object sender, EventArgs e) =>
            AtualizarCamposParciaisAACBS(!executandoAACBS);

        private void AtualizarCamposParciaisAACBS(bool habilitar)
        {
            var parcial = cmbAACBSOpcaoPagamento.SelectedIndex == 1;
            txtAACBSValoresParciais.Enabled = txtAACBSValorParcial.Enabled = habilitar && parcial;
        }

        private void BtnAACBSSalvarRetorno_Click(object sender, EventArgs e)
        {
            if (string.IsNullOrEmpty(ultimoXmlAACBS)) return;
            using (var dialogo = new SaveFileDialog { Filter = "XML (*.xml)|*.xml", FileName = "retorno-aacbs.xml" })
            {
                if (dialogo.ShowDialog(this) != DialogResult.OK) return;
                try
                {
                    File.WriteAllText(dialogo.FileName, ultimoXmlAACBS, new UTF8Encoding(false));
                }
                catch (IOException)
                {
                    MessageBox.Show(this, "Não foi possível gravar o XML no local escolhido.", "AACBS");
                }
                catch (UnauthorizedAccessException)
                {
                    MessageBox.Show(this, "Sem permissão para gravar o XML no local escolhido.", "AACBS");
                }
            }
        }
    }
}
