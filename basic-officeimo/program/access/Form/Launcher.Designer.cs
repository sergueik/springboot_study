using System;
using System.IO;
using System.Linq;
using System.Threading;
using System.Text.RegularExpressions;
using System.Windows.Forms;
using System.ComponentModel;
using System.Drawing;
using System.Data;
using System.Diagnostics;
using System.Collections.Generic;

using Utils;

/**
 * Copyright 2026 Serguei Kouzmine
 */

namespace Launcher {

	public partial class Launcher : Form {

		private Button button1;
		private Button button2;
		private Button button3;
		private OpenFileDialog openFileDialog1;
		private TextBox textBox1;
		// TODO: add to components
		private TextBox textBox3;
		private TabControl tabcontrol;
		private ComboBox combobox1;
		private Label label1;
		private Label label2;
		private Label label3;
		private Label lblImage;
		private TableLayoutPanel tableLayoutPanel;
		private List<ExtractionTarget> values = new List<ExtractionTarget> { };
		private IDictionary<string,CheckBox> checkBoxes = new Dictionary<string,CheckBox>();
		private FlowLayoutPanel flowLayoutPanel1;
			
		private void InitializeComponent() {
			
			this.openFileDialog1 = new OpenFileDialog();
			this.button1 = new Button();
			this.button2 = new Button();
			this.textBox1 = new TextBox();
			this.textBox3 = new TextBox();
			this.SuspendLayout();


			this.label2 = new Label() {
				Text = "Extract",
				AutoSize = true,
				Anchor = AnchorStyles.Left
			};
			// 
			// openFileDialog1
			// 
			this.openFileDialog1.DefaultExt = "vsdx";
			this.openFileDialog1.Filter = "chm files (*.chm)|*.chm|vsdx files (*.vsdx)|*.vsdx|All files (*.*)|*.*";
			this.openFileDialog1.FilterIndex = 0;
			this.openFileDialog1.RestoreDirectory = true;
			this.openFileDialog1.Title = "Browse Files";

			this.label1 = new Label() { 
				Text = "File",
				AutoSize = true,
				Anchor = AnchorStyles.Left
			};

			// 
			// button1
			// 
			this.button1.Name = "button1";
			this.button1.Text = "Browse..";
			this.button1.AutoSize = true;
			this.button1.TabIndex = 1;
			button1.Click += button1_Click;


			flowLayoutPanel1 = new FlowLayoutPanel();
			flowLayoutPanel1.AutoSize = true;
			flowLayoutPanel1.Dock = DockStyle.Fill;
			flowLayoutPanel1.WrapContents = false;
			
			// 
			// button2
			// 
			this.button2.Name = "button2";
			this.button2.TabIndex = 2;
			this.button2.Text = "Extract";

			// 
			// textBox1
			// 
			this.textBox1.Name = "textBox1";
			this.textBox1.TabIndex = 3;
			this.textBox1.AutoSize = true;
			this.textBox1.Dock = DockStyle.Fill;
			
			// 
			// textBox3
			// 
			this.textBox3.Margin = new Padding(4);
			this.textBox3.Multiline = true;
			this.textBox3.Name = "textBox3";
			this.textBox3.ReadOnly = true;
			this.textBox3.ScrollBars = ScrollBars.Vertical;
			this.textBox3.WordWrap = false;
			this.textBox3.Dock = DockStyle.Fill;
	
			this.values.AddRange((IEnumerable<ExtractionTarget>)Enum.GetValues(typeof(ExtractionTarget)));
			this.tabcontrol = new TabControl {
				Dock = DockStyle.Fill
			};
			this.tabcontrol.SuspendLayout();
			foreach (var value in this.values) {
				var label = value.ToString();
				var tabPage = new TabPage(label);
				tabPage.Controls.Add(new RichTextBox {
					Dock = DockStyle.Fill,
					ReadOnly = true,
					WordWrap = true,
					DetectUrls = false,
					Font = new Font(FontFamily.GenericMonospace, 9.0F),
					BackColor = SystemColors.Window,
					Text = ""						
				});
				this.tabcontrol.TabPages.Add(tabPage);
			}
			this.tabcontrol.ResumeLayout();
			string[] extractionLabels = values.Select(element => element.ToString()).ToList().ToArray();

			foreach (var value in this.values) {
				var label = value.ToString();
				checkBoxes.Add(label, new CheckBox {
					Text = label,
					Tag = value,
					Checked = false,
					Enabled = true,
					AutoSize = true,
					Margin = new Padding(3, 6, 12, 3)
				});
				System.Diagnostics.Debug.WriteLine(label);
			}

			this.flowLayoutPanel1.Controls.AddRange(checkBoxes.Values.ToArray());
			
			this.flowLayoutPanel1.Controls.Add(new ComboBox() {
				Name = "combobox1",
				DropDownStyle = ComboBoxStyle.DropDownList,
				Width = 150,
				Items = { "All Pages" },
				SelectedIndex = 0,
				Enabled = false 
			});
			this.combobox1 = (ComboBox)this.flowLayoutPanel1.Controls.Find("combobox1", false).First();

			// 
			// label3
			// 
			this.label3 = new Label() { 
				Text = String.Format("Version {0}", versionString ),
				AutoSize = true,
				Anchor = AnchorStyles.Right
			};

			// 
			// Launcher
			// 
			this.AutoScaleDimensions = new System.Drawing.SizeF(11F, 24F);
			// this.AutoScaleMode = System.Windows.Forms.AutoScaleMode.Font;
			tableLayoutPanel = new TableLayoutPanel { 
				Dock = DockStyle.Fill,
				ColumnCount = 3,
				RowCount = 4,
				Padding = new Padding(8)
			};
			tableLayoutPanel.ColumnStyles.Add(new ColumnStyle(SizeType.Absolute, 70));
			tableLayoutPanel.ColumnStyles.Add(new ColumnStyle(SizeType.Percent, 100));
			tableLayoutPanel.ColumnStyles.Add(new ColumnStyle(SizeType.AutoSize));
			tableLayoutPanel.RowStyles.Add(new RowStyle(SizeType.AutoSize));
			tableLayoutPanel.RowStyles.Add(new RowStyle(SizeType.AutoSize));
			tableLayoutPanel.RowStyles.Add(new RowStyle(SizeType.Percent, 100));
			tableLayoutPanel.RowStyles.Add(new RowStyle(SizeType.AutoSize));

			tableLayoutPanel.Controls.Add(this.label1, 0, 0);
			tableLayoutPanel.Controls.Add(this.textBox1, 1, 0);
			tableLayoutPanel.Controls.Add(this.button1, 2, 0);
			tableLayoutPanel.Controls.Add(this.label2, 0, 1);
			tableLayoutPanel.Controls.Add(this.flowLayoutPanel1, 1, 1);
			tableLayoutPanel.Controls.Add(this.button2, 2, 1);
			tableLayoutPanel.Controls.Add(this.tabcontrol, 0, 2);
			tableLayoutPanel.SetColumnSpan(this.tabcontrol, 3);
			tableLayoutPanel.Controls.Add(this.textBox3, 0, 3);
			tableLayoutPanel.SetColumnSpan(textBox3, 2);
			tableLayoutPanel.Controls.Add(label3, 2, 3);
			this.Controls.Add(this.tableLayoutPanel);

			this.Margin = new System.Windows.Forms.Padding(4);
			this.Name = "Launcher";
			this.Text = "VBA Inspector";
			this.Size = new Size(1000, 700);
			this.ResumeLayout(false);
			this.PerformLayout();

		}

	}
	public enum ExtractionTarget
	{
		Modules,
		Forms,
		Queries,
		Reports,
		Tables,
		References
	}
	
}

