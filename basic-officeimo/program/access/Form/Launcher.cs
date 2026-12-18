using System;
using System.IO;
using System.Linq;
using System.Threading;
using System.Text.RegularExpressions;
using System.Windows.Forms;
using System.ComponentModel;
using System.Drawing;
using System.Data;
using System.Collections.Generic;

using Utils;

/**
 * Copyright 2026 Serguei Kouzmine
 */
namespace Launcher {


	public partial class Launcher : Form {

		private const string versionString = "0.1.0";
		private const string initialDirectory = @"C:\";
		private IniFile iniFile = IniFile.FromFile(Path.Combine(AppDomain.CurrentDomain.BaseDirectory, "config.ini"));
		private	string file = @"c:\Program Files\Oracle\VirtualBox\VirtualBox.chm";
		// docker-machine ip

		[STAThread]
		public static void Main() {
			// use GDI
			Application.SetCompatibleTextRenderingDefault(false);
			Application.EnableVisualStyles();

			// Log.Information("Application started.");

			Application.Run(new Launcher());
		}

		public Launcher() {
			string fileName = readValue("Access", "fileName", "basic.accdb");
			string lastBrowseDir  = readValue("Access","lastBrowseDir", "");
			if (lastBrowseDir.Equals(""))
				lastBrowseDir = AppDomain.CurrentDomain.BaseDirectory;
			file = Path.Combine(lastBrowseDir, fileName );

			InitializeComponent();
		}

		private void button1_Click(object sender, EventArgs e) {
			if (openFileDialog1.ShowDialog() == System.Windows.Forms.DialogResult.OK) {
				file = openFileDialog1.FileNames.First();
				// textBox1.Text = Chm.title(file);
			}
		}


		private void button2_Click(object sender, EventArgs e) {
		}

		// will be used later
		private void appendLog(string message) {
			var control = textBox3 as System.Windows.Forms.TextBoxBase;
		    if (control.InvokeRequired) {
		        control.Invoke(new Action(() => appendLog(message)));
		        return;
		    }

		    control.AppendText(message + Environment.NewLine);
		}

		private string readValue(string section, string key, string defaultValue) {
			var	value = defaultValue;
			try {
				value = iniFile[section][key];
				if (value == null)
					value = defaultValue;
			} catch (Exception) {
				// ignore
			}
			return value;
		}
	

	}
}

