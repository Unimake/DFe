using System;
using System.IO;
using System.Text;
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

        private void AACBSContextoAlterado(object sender, EventArgs e)
        {
            // Um link só pode ser usado com o tíquete, a base e a família de sua origem.
            txtAACBSUrlAssinada.Clear();
            txtAACBSExpiracao.Clear();
        }

        private async void BtnAACBSAutenticar_Click(object sender, EventArgs e)
        {
            var id = txtAACBSClientID.Text;
            var segredo = txtAACBSClientSecret.Text;
            await ExecutarAACBS(
                () => ExemploAACBS.Autenticar(ExemploAACBS.CriarConfiguracao(id, segredo)),
                retorno => txtAACBSRetorno.Text = (retorno.HttpStatusCode == 0
                    ? "Token reutilizado do cache; nenhuma chamada HTTP."
                    : "Autenticação: HTTP " + (int)retorno.HttpStatusCode) +
                    Environment.NewLine + "Código OAuth: " + (retorno.CodigoOAuth ?? "não informado/reconhecido") +
                    Environment.NewLine + "Token utilizável: " + (retorno.TokenDisponivel ? "sim" : "não") +
                    Environment.NewLine + "O token não é exibido nem salvo. Não é necessário clicar aqui antes das consultas.");
        }

        private async void BtnAACBSConsultarDebitos_Click(object sender, EventArgs e)
        {
            var id = txtAACBSClientID.Text;
            var segredo = txtAACBSClientSecret.Text;
            var cnpj = txtAACBSCnpjBase.Text;
            await ExecutarAACBS(
                () => ExemploAACBS.ConsultarDebitos(cnpj, ExemploAACBS.CriarConfiguracao(id, segredo)),
                retorno =>
                {
                    RegistrarAberturaAACBS(retorno.Result.TiqueteSolicitacao, TipoConsultaAACBS.Debitos);
                    ExibirRetornoAACBS(retorno, "Abertura de débitos. Guarde o tíquete e a base da matriz antes de abrir outra solicitação.");
                });
        }

        private async void BtnAACBSConsultarCreditos_Click(object sender, EventArgs e)
        {
            var id = txtAACBSClientID.Text;
            var segredo = txtAACBSClientSecret.Text;
            var cnpj = txtAACBSCnpjBase.Text;
            await ExecutarAACBS(
                () => ExemploAACBS.ConsultarCreditos(cnpj, ExemploAACBS.CriarConfiguracao(id, segredo)),
                retorno =>
                {
                    RegistrarAberturaAACBS(retorno.Result.TiqueteSolicitacao, TipoConsultaAACBS.Creditos);
                    ExibirRetornoAACBS(retorno, "Abertura de créditos. Guarde o tíquete e a base da matriz antes de abrir outra solicitação.");
                });
        }

        private async void BtnAACBSConsultarSituacao_Click(object sender, EventArgs e)
        {
            var id = txtAACBSClientID.Text;
            var segredo = txtAACBSClientSecret.Text;
            var tiquete = txtAACBSTiquete.Text;
            await ExecutarAACBS(
                () => ExemploAACBS.ConsultarSituacao(tiquete, ExemploAACBS.CriarConfiguracao(id, segredo)),
                retorno => ExibirRetornoAACBS(retorno,
                    "Situação: " + retorno.Result.Situacao + ". Consulte o link quando a situação for Concluida."));
        }

        private async void BtnAACBSConsultarLink_Click(object sender, EventArgs e)
        {
            var id = txtAACBSClientID.Text;
            var segredo = txtAACBSClientSecret.Text;
            var tiquete = txtAACBSTiquete.Text;
            // Não reaproveite silenciosamente o link anterior se esta consulta falhar.
            txtAACBSUrlAssinada.Clear();
            txtAACBSExpiracao.Clear();
            await ExecutarAACBS(
                () => ExemploAACBS.ConsultarLink(tiquete, ExemploAACBS.CriarConfiguracao(id, segredo)),
                retorno =>
                {
                    txtAACBSUrlAssinada.Text = retorno.Result.UrlAssinada ?? string.Empty;
                    txtAACBSExpiracao.Text = retorno.Result.UrlAssinadaExpiraEmField ?? string.Empty;
                    ExibirRetornoAACBS(retorno, "Link e expiração copiados para o download. A URL assinada é sensível.");
                });
        }

        private async void BtnAACBSBaixarArquivo_Click(object sender, EventArgs e)
        {
            var tipo = cmbAACBSTipoConsulta.SelectedIndex == 0 ? TipoConsultaAACBS.Debitos : TipoConsultaAACBS.Creditos;
            var cnpj = txtAACBSCnpjBase.Text;
            var tiquete = txtAACBSTiquete.Text;
            var url = txtAACBSUrlAssinada.Text;
            var expiraEm = txtAACBSExpiracao.Text;
            await ExecutarAACBS(
                () => ExemploAACBS.BaixarArquivo(tipo, cnpj, tiquete, url, expiraEm),
                retorno => ExibirRetornoAACBS(retorno,
                    "Arquivo convertido pela DLL para XML. Uma lista vazia pode ser um retorno válido de consulta incremental."));
        }

        private void RegistrarAberturaAACBS(string tiquete, TipoConsultaAACBS tipo)
        {
            if (string.IsNullOrEmpty(tiquete)) return; // Erro de negócio continua visível no XML.
            txtAACBSTiquete.Text = tiquete;
            cmbAACBSTipoConsulta.SelectedIndex = tipo == TipoConsultaAACBS.Debitos ? 0 : 1;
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
        private async Task ExecutarAACBS<T>(Func<T> executar, Action<T> exibir)
        {
            if (executandoAACBS) return;
            executandoAACBS = true;
            ultimoXmlAACBS = null;
            txtAACBSRetorno.Text = "Executando a operação solicitada...";
            AlterarControlesAACBS(false);
            try
            {
                var retorno = await Task.Run(executar);
                if (!IsDisposed && !Disposing) exibir(retorno);
            }
            catch (AACBSAutenticacaoException ex)
            {
                if (!IsDisposed && !Disposing)
                    txtAACBSRetorno.Text = "Falha na autenticação auxiliar. HTTP OAuth: " + (int)ex.HttpStatusCode +
                        Environment.NewLine + "Código OAuth: " + (ex.CodigoOAuth ?? "não informado/reconhecido") +
                        Environment.NewLine + "A operação fiscal não foi enviada.";
            }
            catch (Exception)
            {
                // Não use ex.ToString(): exceções técnicas podem conter URLs assinadas ou dados remotos.
                if (!IsDisposed && !Disposing)
                    txtAACBSRetorno.Text = "Não foi possível concluir a operação. Confira os campos, o ambiente e o acesso à rede. " +
                        "Nenhuma repetição automática foi realizada. A falha técnica não confirma credencial inválida. " +
                        "Antes de abrir outra solicitação, confira se já existe um tíquete para retomar.";
            }
            finally
            {
                executandoAACBS = false;
                if (!IsDisposed && !Disposing) AlterarControlesAACBS(true);
            }
        }

        private void AlterarControlesAACBS(bool habilitar)
        {
            txtAACBSClientID.Enabled = txtAACBSClientSecret.Enabled = txtAACBSCnpjBase.Enabled = habilitar;
            txtAACBSTiquete.Enabled = cmbAACBSTipoConsulta.Enabled = habilitar;
            txtAACBSUrlAssinada.Enabled = txtAACBSExpiracao.Enabled = habilitar;
            btnAACBSAutenticar.Enabled = btnAACBSConsultarDebitos.Enabled = btnAACBSConsultarCreditos.Enabled = habilitar;
            btnAACBSConsultarSituacao.Enabled = btnAACBSConsultarLink.Enabled = btnAACBSBaixarArquivo.Enabled = habilitar;
            btnAACBSSalvarRetorno.Enabled = habilitar && !string.IsNullOrEmpty(ultimoXmlAACBS);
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
