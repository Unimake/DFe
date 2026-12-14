using Unimake.Business.DFe.Servicos;

namespace Unimake.DFe.Test.AACBS.Validacao
{
    internal static class AACBSDominiosContrato
    {
        // Expectativas do contrato atual, independentes dos tipos e validadores da DLL.
        internal static int[] Origens(TipoConsultaAACBS familia) => familia == TipoConsultaAACBS.Debitos
            ? new[] { 0, 20, 21, 22, 23, 24, 25, 26, 27, 28, 29, 30, 31, 32, 33, 34, 50, 51, 52, 53, 54, 55, 56 }
            : new[] { 0, 20, 23, 32, 52 };

        internal static int[] Documentos => new[] { 55, 57, 62, 63, 65, 66, 67, 83, 91, 92, 93, 97, 98 };

        internal static TipoConsultaAACBS[] Familias => new[] { TipoConsultaAACBS.Debitos, TipoConsultaAACBS.Creditos };

        internal static TipoAmbiente[] Ambientes => new[] { TipoAmbiente.Producao, TipoAmbiente.Homologacao };

        internal static int[] OrigensInvalidas(TipoConsultaAACBS familia) => familia == TipoConsultaAACBS.Debitos
            ? new[] { -1, 1, 19, 35, 49, 57, 999 }
            : new[] { -1, 1, 21, 22, 24, 25, 26, 27, 28, 29, 30, 31, 33, 34, 50, 51, 53, 54, 55, 56, 999 };

        internal static int[] DocumentosInvalidos => new[] { -1, 0, 54, 56, 64, 68, 94, 99, 999 };
    }
}
