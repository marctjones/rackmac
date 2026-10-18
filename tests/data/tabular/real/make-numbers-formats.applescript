on run argv
	set outDir to item 1 of argv
	tell application "Numbers"
		set d to make new document
		tell d
			tell active sheet
				tell table 1
					set row count to 4
					set column count to 7
					set header row count to 1
					set header column count to 0
					set heads to {"Text", "Number", "Currency", "Percent", "Date", "Checkbox", "Empty"}
					repeat with c from 1 to 7
						set value of cell c of row 1 to item c of heads
					end repeat
					set format of column 1 to text
					set format of column 2 to number
					set format of column 3 to currency
					set format of column 4 to percent
					set format of column 5 to date and time
					set format of column 6 to checkbox
					repeat with r from 2 to 4
						set value of cell 1 of row r to ("PRIV-00" & r)
						set value of cell 2 of row r to (r * 1234.5)
						set value of cell 3 of row r to (r * 99.99)
						set value of cell 4 of row r to (r / 10)
						set value of cell 5 of row r to (current date)
						set value of cell 6 of row r to (r is 3)
					end repeat
				end tell
			end tell
		end tell
		export d to POSIX file (outDir & "/numbers-formats.csv") as CSV
		close d saving no
	end tell
end run
