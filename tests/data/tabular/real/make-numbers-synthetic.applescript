on run argv
	set outDir to item 1 of argv
	tell application "Numbers"
		set d to make new document
		tell d
			tell active sheet
				tell table 1
					set row count to 7
					set column count to 6
					set header row count to 1
					set header column count to 0
					set vals to {{"ID", "Matter", "Description", "Amount", "Due", "Note"}, ¬
						{"007", "Smith v. Jones", "Call re: \"settlement\", then email", 1234.5, "2026-10-17", "plain"}, ¬
						{"008", "Acme, Inc.", "Line one" & linefeed & "line two", 99, "2026-11-01", "has a line break"}, ¬
						{"009", "Müller & Söhne", "日本語 and café", 0.5, "2026-12-31", "non-ASCII"}, ¬
						{"010", "semi;colon", "tab" & tab & "inside", -12, "2027-01-15", "tab in a cell"}, ¬
						{"011", "", "trailing space ", 1000000, "2027-02-01", "empty matter"}, ¬
						{"012", "=SUM(1,2)", "+starts with plus", 3, "2027-03-01", "formula-like text"}}
					repeat with r from 1 to 7
						repeat with c from 1 to 6
							set v to item c of item r of vals
							set value of cell c of row r to v
						end repeat
					end repeat
				end tell
			end tell
		end tell
		export d to POSIX file (outDir & "/numbers-synthetic.csv") as CSV
		close d saving no
	end tell
end run
