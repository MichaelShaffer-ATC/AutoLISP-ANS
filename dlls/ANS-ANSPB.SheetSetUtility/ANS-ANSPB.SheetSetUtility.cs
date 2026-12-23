// ANS-ANSPB.SheetSetUtility.cs
// Thin wrapper around the Sheet Set Manager API for ANS-ProjectPublish_ANSPB.lsp
//
// (ANSPB:GetSheetSetSheets "<dst path or "">" "<dwg full path>")
//   dst given : uses that sheet set (opened read-only for the call if not already open)
//   dst ""    : searches the sheet sets open in Sheet Set Manager for one containing the dwg
// Returns nil, or ("<dst>" "<set name>" ("<number>" "<title>" "<layout>" "<dwg>" T|nil) ...)
//   The last item of each sheet is its "Include for Publish" flag.
//
// Build: Class Library (.NET Framework 4.8 for AutoCAD 2021-2024, net8.0-windows for 2025+)
//   References (Copy Local = False): AcCoreMgd, AcDbMgd, AcSmComponents.Interop
//   Update the SSM alias to the interop namespace for your AutoCAD version.

// Command line testing: (ANSPB:GetSheetSetSheets "" (strcat (getvar "DWGPREFIX") (getvar "DWGNAME")))
// Reference for AutoCAD 2025+ (ACSMCOMPONENTS25Lib), AutoCAD 2024 (ACSMCOMPONENTS24Lib), etc.

using System;
using System.Collections.Generic;
using System.IO;
using Autodesk.AutoCAD.DatabaseServices;
using Autodesk.AutoCAD.Runtime;
using SSM = ACSMCOMPONENTS25Lib; // AutoCAD 2025-2026 (R25). AutoCAD 2027+ (R26) uses AcSmComponents26

[assembly: CommandClass(typeof(ANS.ANSPB.SheetSetUtility))]

namespace ANS.ANSPB
{
    public class SheetSetUtility
    {
        [LispFunction("ANSPB:GetSheetSetSheets")]
        public ResultBuffer GetSheetSetSheets(ResultBuffer args)
        {
            TypedValue[] a = args?.AsArray() ?? new TypedValue[0];
            string dst = a.Length > 0 ? a[0].Value as string : null;
            string dwg = a.Length > 1 ? a[1].Value as string : null;

            SSM.AcSmSheetSetMgr mgr = null;
            SSM.AcSmDatabase db = null;
            bool opened = false;

            try
            {
                mgr = new SSM.AcSmSheetSetMgr();
                if (File.Exists(dst))
                {
                    db = FindOpen(mgr, d => SamePath(d.GetFileName(), dst));
                    if (db == null)
                    {
                        int before = CountOpen(mgr);
                        db = mgr.OpenDatabase(dst, false);
                        opened = CountOpen(mgr) > before; // only close it later if this call actually opened it
                    }
                }
                else if (!string.IsNullOrEmpty(dwg))
                {
                    db = FindOpen(mgr, d => GetSheets(d).Exists(s => SamePath(s.Dwg, dwg)));
                }
                SSM.AcSmSheetSet ss = db?.GetSheetSet();
                if (ss == null) return null; // no sheet set, or one Sheet Set Manager hasn't finished loading

                var rb = new ResultBuffer(
                    new TypedValue((int)LispDataType.ListBegin),
                    Text(db.GetFileName()),
                    Text(ss.GetName()));

                rb.Add(new TypedValue((int)LispDataType.ListBegin)); // sheet set properties
                foreach (var p in GetProperties(ss))
                {
                    rb.Add(new TypedValue((int)LispDataType.ListBegin));
                    rb.Add(Text(p.Name));
                    rb.Add(Text(p.Value));
                    rb.Add(new TypedValue((int)LispDataType.ListEnd));
                }
                rb.Add(new TypedValue((int)LispDataType.ListEnd));

                foreach (var s in GetSheets(db))
                {
                    rb.Add(new TypedValue((int)LispDataType.ListBegin));
                    rb.Add(Text(s.Number));
                    rb.Add(Text(s.Title));
                    rb.Add(Text(s.Layout));
                    rb.Add(Text(s.Dwg));
                    rb.Add(new TypedValue((int)(s.Include ? LispDataType.T_atom : LispDataType.Nil)));
                    rb.Add(new TypedValue((int)LispDataType.ListEnd));
                }
                rb.Add(new TypedValue((int)LispDataType.ListEnd));
                return rb;
            }
            catch (System.Exception ex)
            {
                Autodesk.AutoCAD.ApplicationServices.Application.DocumentManager.MdiActiveDocument?
                    .Editor.WriteMessage("\nANSPB:GetSheetSetSheets error: " + ex.GetType().Name + ": " + ex.Message + "\n" + ex.StackTrace);
                return null;
            }
            finally
            {
                if (opened && mgr != null && db != null) try { mgr.Close(db); } catch { }
            }
        }

        // Sheet Set Custom Properties (sheet-level property definitions skipped) and Project Control fields
        private static List<(string Name, string Value)> GetProperties(SSM.AcSmSheetSet ss)
        {
            var list = new List<(string Name, string Value)>();

            // Project Control: late bound, so a version without these calls just returns blanks
            dynamic dyn = ss;
            list.Add(("@PROJECTNAME", Try(() => (string)dyn.GetProjectName())));
            list.Add(("@PROJECTNUMBER", Try(() => (string)dyn.GetProjectNumber())));
            list.Add(("@PROJECTPHASE", Try(() => (string)dyn.GetProjectPhase())));
            list.Add(("@PROJECTMILESTONE", Try(() => (string)dyn.GetProjectMilestone())));

            SSM.IAcSmEnumProperty en = Try(() => ss.GetCustomPropertyBag().GetPropertyEnumerator());
            while (en != null)
            {
                string name = null;
                SSM.AcSmCustomPropertyValue val = null;
                try { en.Next(out name, out val); } catch { break; }
                if (string.IsNullOrEmpty(name)) break;

                if ((Try(() => (int)val.GetFlags()) & 2) != 0) continue; // 2 = CUSTOM_SHEET_PROP (per-sheet property, not the set's)
                list.Add((name.Trim().ToUpperInvariant(), Try(() => Convert.ToString(val.GetValue()))));
            }
            return list;
        }

        // All sheets in Sheet Set Manager order (subsets walked recursively)
        private static List<(string Number, string Title, string Layout, string Dwg, bool Include)> GetSheets(SSM.AcSmDatabase db)
        {
            var list = new List<(string, string, string, string, bool)>();
            Walk(db.GetSheetSet()?.GetSheetEnumerator(), list);
            return list;
        }

        private static void Walk(SSM.IAcSmEnumComponent en, List<(string, string, string, string, bool)> list)
        {
            for (SSM.IAcSmComponent c = en?.Next(); c != null; c = en.Next())
            {
                if (c is SSM.IAcSmSheet s)
                {
                    SSM.AcSmAcDbLayoutReference lay = Try(() => s.GetLayout());
                    string dwg = Try(() => lay?.ResolveFileName());
                    if (string.IsNullOrEmpty(dwg)) dwg = Try(() => lay?.GetFileName());
                    bool include = !Try(() => s.GetDoNotPlot(), false); // "Include for Publish" is stored as DoNotPlot

                    list.Add((Try(() => s.GetNumber()), Try(() => s.GetTitle()), Try(() => lay?.GetName()), dwg, include));
                }
                else if (c is SSM.IAcSmSubset sub)
                {
                    Walk(sub.GetSheetEnumerator(), list);
                }
            }
        }

        private static SSM.AcSmDatabase FindOpen(SSM.AcSmSheetSetMgr mgr, Predicate<SSM.AcSmDatabase> match)
        {
            SSM.IAcSmEnumDatabase en = mgr.GetDatabaseEnumerator();
            for (SSM.AcSmDatabase d = en.Next(); d != null; d = en.Next())
                if (Try(() => match(d))) return d;
            return null;
        }

        private static int CountOpen(SSM.AcSmSheetSetMgr mgr)
        {
            int n = 0;
            SSM.IAcSmEnumDatabase en = mgr.GetDatabaseEnumerator();
            while (en.Next() != null) n++;
            return n;
        }

        private static bool SamePath(string a, string b) =>
            !string.IsNullOrEmpty(a) && !string.IsNullOrEmpty(b) &&
            string.Equals(Path.GetFullPath(a).TrimEnd('\\'), Path.GetFullPath(b).TrimEnd('\\'), StringComparison.OrdinalIgnoreCase);

        private static TypedValue Text(string value) => new TypedValue((int)LispDataType.Text, value ?? "");

        private static T Try<T>(Func<T> get, T fallback = default)
        {
            try { return get(); } catch { return fallback; }
        }
    }
}