using System;
using System.Diagnostics;
using System.Linq;
using System.Collections.Generic;


namespace AccessVBAInspect
{
    public class Logger
    {

        private bool debug = false;
        public bool Debug
        {
            get { return debug; }
            set { debug = value; }
        }
        public static void Log(String line)
        {
            // Visual Studio does not provide a single,J universal API specifically designed to detect the IDE itself
            // one should proceed indirectly
            if (Debugger.IsAttached)
            {
                // outside of Debug configuration the Debug.WriteLine() calls are normally removed by compilation
                System.Diagnostics.Debug.WriteLine(line);
            }
            else
            {
                Console.Error.WriteLine(line);
            }
        }

        public static void writeProcessLogs(List<string> logs)
        {
            Log(String.Join(Environment.NewLine, logs));
        }

        public static void writeResults(Dictionary<string, List<string>> results, string[] targets)
        {
            foreach (KeyValuePair<string, List<string>> result in results)
            {
                if (targets.Contains(result.Key))
                    Log(result.Value.Count > 0 ? String.Format("{0} {1}:\n{2}", result.Value.Count, result.Key, String.Join(Environment.NewLine, result.Value)) : String.Format("no {0}", result.Key));
            }
        }

    }
}
