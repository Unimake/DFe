using Unimake.Business.DFe.Servicos;
using Unimake.Business.DFe.Xml.NFe;
using Xunit;

namespace Unimake.DFe.Test.CTeOS.Servicos
{
    [Trait("DFe", "CTeOS")]
    public class ConsultaCadastroCnpjWsTest : ConsultaCadastroAlternativaTestBase
    {
        protected override TipoDFe TipoDocumento => TipoDFe.CTeOS;

        protected override Business.DFe.Servicos.NFe.ConsultaCadastro CriarServico(ConsCad xml, Configuracao configuracao) =>
            new Business.DFe.Servicos.CTeOS.ConsultaCadastro(xml, configuracao);
    }
}
