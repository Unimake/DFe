using Unimake.Business.DFe.Servicos;
using Unimake.Business.DFe.Xml.NFe;
using Xunit;

namespace Unimake.DFe.Test.NFCe.Servicos
{
    [Trait("DFe", "NFCe")]
    public class ConsultaCadastroCnpjWsTest : ConsultaCadastroAlternativaTestBase
    {
        protected override TipoDFe TipoDocumento => TipoDFe.NFCe;

        protected override Business.DFe.Servicos.NFe.ConsultaCadastro CriarServico(ConsCad xml, Configuracao configuracao) =>
            new Business.DFe.Servicos.NFCe.ConsultaCadastro(xml, configuracao);
    }
}
