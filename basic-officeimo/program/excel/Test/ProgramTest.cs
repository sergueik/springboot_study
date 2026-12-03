using System;
using System.Linq;
using System.Collections.Generic;
using System.Reflection;

using NUnit.Framework;
using Program;

namespace Test {

	[TestFixture]
	public class ProgramTest {
		private static readonly string name = Assembly.GetExecutingAssembly().GetName().Name;
		
		[Test]
		public void test1() {
			List<ExtractionTarget> targets = new List<ExtractionTarget> { };
			// Error CS0023: Operator '.' cannot be applied to operand of type 'void'
			targets.AddRange((IEnumerable<ExtractionTarget>)Enum.GetValues(typeof(ExtractionTarget)));
			Console.Error.WriteLine(String.Format(
				@"Usage: {0} -extract=[{1}] -inputfile=<filename> -outputfile=<filename>", 
				name, 
				String.Join(",", targets.Select(element => element.ToString()).ToList().ToArray())));
		}
		
		[Test]
		public void test2() {
			IEnumerable<string>targets = Enum.GetValues(typeof(ExtractionTarget)).Cast<ExtractionTarget>().Select(element => element.ToString());

			Console.Error.WriteLine(String.Format(
				@"Usage: {0} -extract=[{1}] -inputfile=<filename> -outputfile=<filename>",
				name,
				String.Join(",", targets.ToArray())));
		}

	}
}
