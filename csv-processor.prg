*!*	CSVProcessor

*!*	A VFP class to process CSV files

* dependencies
IF _VFP.StartMode = 0
	DO LOCFILE("namer.prg")
ELSE
	DO namer.prg
ENDIF

* install itself
IF !SYS(16) $ SET("Procedure")
	SET PROCEDURE TO (SYS(16)) ADDITIVE
ENDIF

#DEFINE SAFETHIS			ASSERT !USED("This") AND TYPE("This") == "O"

#DEFINE MAXCOLUMNS		254
#DEFINE MAXCHARSIZE		254
#DEFINE COLUMNDEFSIZE	18

#DEFINE BOM_UNICODE_16_LE	0hFFFE
#DEFINE BOM_UNICODE_16_BE	0hFEFF
#DEFINE BOM_UTF8				0hEFBBBF
#DEFINE BOM_UTF8_START		0hEFBB
#DEFINE BOM_UTF8_END			0hBF

* conversion flags
#DEFINE CSVP_CF_DBCSTOSINGLE		1

DEFINE CLASS _CSVProcessor AS Custom

	* a name controller to set valid cursor and field names
	ADD OBJECT NameController AS Namer

	* properties related to the resulting cursor(s)/table(s)
	CursorName = ""
	* set this property to append to an existing cursor/table
	WorkArea = ""
	* how to react when table already exists in the database
	DropExistingTable = .F.
	* Cursor fields / CSV Columns mapping collection
	ADD OBJECT FieldMapping AS Collection
	* CSV Columns type collection
	ADD OBJECT FieldTypes AS Collection
	* multiple cursor support
	MultipleCursors = .F.
	ADD OBJECT MultipleCursorsNames AS Collection

	* properties related to how data is stored in the CSV file
	* the CSV file has a header row?
	HeaderRow = .T.
	* number of rows to skip at the beginning of the file
	SkipRows = 0
	* how rows are delimited
	RowSeparator = "" + 0h0d0a
	EncodedRowSeparator = ""
	* how values are separated
	ValueSeparator = ","
	* how values are delimited
	ValueDelimiter = '"'
	* inline newlines may be delimited
	InlineDelimitedNewLine = .F.
	* how newlines are inserted in a value (.NULL. if newlines are not transformed)
	NewLine = .NULL.
	TransformedNewLine = "" + 0h0d0a
	* set to non-empty to use escape chars (on input)
	EscapeChar = ""
	* boxed data
	BoxedData = .F.
	BoxedRowDelimiters = "||"
	BoxedSeparator = "-----"
	RXBoxedSeparator = "^-+$"

	* the decimal point
	DecimalPoint = "."
	* thousands separator (.NULL. if numbers don't have separators)
	ThousandsSeparator = .NULL.
	* number unmask before scanning
	NumberUnmask = .F.

	* Code page translation status while creating columns
	CPTrans = .T.

	* value for .T. (.NULL., if no logical values)
	LogicalTrue = "T"
	* value for .F. (.NULL., if no logical values)
	LogicalFalse = "F"

	* how dates are formatted
	DatePattern = "%4Y-%2M-%2D"
	* how datetimes are formatted
	DateTimePattern = "%4Y-%2M-%2D %2h:%2m:%2s"
	DIMENSION AutoDatePatterns[1]
	* month names, if needed for date anda datetime scanning
	MonthNames = "Jan:1:Feb:2:Mar:3:Apr:4:May:5:Jun:6:Jul:7:Aug:8:Sep:9:Oct:10:Nov:11:Dec:12"
	* ante- and post-meridian signatures
	AnteMeridian = "AM"
	PostMeridian = "PM"
	* century years
	CenturyYears = 0
	* Regular expressions pattern alternatives
	RXDatePattern = "([0-9]{4})-(0[1-9]|1[0-2])-(0[1-9]|[1-2][0-9]|3[0-1])"
	RXDateReformatter = "{^$1-$2-$3}"
	RXDateTimePattern = "([0-9]{4})-(0[1-9]|1[0-2])-(0[1-9]|[1-2][0-9]|3[0-1])[ T]([0-1][0-9]|2[0-3]):([0-5][0-9]):([0-5][0-9])"
	RXDateTimeReformatter = "{^$1-$2-$3 $4:$5:$6}"

	* encoding for binary fields - General, Varbinary, Blob - (hex|base64|plain)
	BinaryEncoding = "hex"

	* how are .NULL. values represented (can be a string, such as "NULL", or .NULL., in which cases they are replaced by empty values)
	NullValue = ""
	* also, nullify empty values?
	EmptyIsNull = .F.
	* trim exported values?
	Trimmer = .T.
	* trim imported values? (0 = no, 1 = left, 2 = right, 3 = both)
	InTrimmer = 0

	* sample size, to determine column data types (0 = all rows)
	SampleSize = 0

	* Regular expression engine
	RegExpr = .NULL.
	RegExprClass = "VBScript.RegExp"

	* activate regular expression engine for data types: for now, only D and T are supported
	RegularExpressionScanner = ""

	* the column being processed
	ColumnName = ""
	ColumnNumber = 0

	* properties related to the file
	* file handle
	HFile = -1
	* UNICODE encoding
	UTF = 0
	* codepage or locale ID
	RegionalID = 0
	RegionalIDType = 0
	SetCodepage = .F.
	* conversion flags for special cases
	ConversionFlags = CSVP_CF_DBCSTOSINGLE
	* length and position
	FileLength = -1
	FilePosition = -1

	_MemberData = "<VFPData>" + ;
						'<memberdata name="antemeridian" type="property" display="AnteMeridian"/>' + ;
						'<memberdata name="autodatepatterns" type="property" display="AutoDatePatterns"/>' + ;
						'<memberdata name="binaryencoding" type="property" display="BinaryEncoding"/>' + ;
						'<memberdata name="boxeddata" type="property" display="BoxedData"/>' + ;
						'<memberdata name="boxedrowdelimiters" type="property" display="BoxedRowDelimiters"/>' + ;
						'<memberdata name="boxedseparator" type="property" display="BoxedSeparator"/>' + ;
						'<memberdata name="cursorname" type="property" display="CursorName"/>' + ;
						'<memberdata name="centuryyears" type="property" display="CenturyYears"/>' + ;
						'<memberdata name="columnname" type="property" display="ColumnName"/>' + ;
						'<memberdata name="columnnumber" type="property" display="ColumnNumber"/>' + ;
						'<memberdata name="conversionflags" type="property" display="ConversionFlags"/>' + ;
						'<memberdata name="cptrans" type="property" display="CPTrans"/>' + ;
						'<memberdata name="datepattern" type="property" display="DatePattern"/>' + ;
						'<memberdata name="datetimepattern" type="property" display="DatetimePattern"/>' + ;
						'<memberdata name="decimalpoint" type="property" display="DecimalPoint"/>' + ;
						'<memberdata name="dropexistingtable" type="property" display="DropExistingTable"/>' + ;
						'<memberdata name="emptyisnull" type="property" display="EmptyIsNull"/>' + ;
						'<memberdata name="encodedrowseparator" type="property" display="EncodedRowSeparator"/>' + ;
						'<memberdata name="escapechar" type="property" display="EscapeChar"/>' + ;
						'<memberdata name="fieldmapping" type="property" display="FieldMapping"/>' + ;
						'<memberdata name="filelength" type="property" display="FileLength"/>' + ;
						'<memberdata name="fileposition" type="property" display="FilePosition"/>' + ;
						'<memberdata name="headerrow" type="property" display="HeaderRow"/>' + ;
						'<memberdata name="hfile" type="property" display="HFile"/>' + ;
						'<memberdata name="inlinedelimitednewline" type="property" display="InlineDelimitedNewLine"/>' + ;
						'<memberdata name="intrimmer" type="property" display="InTrimmer"/>' + ;
						'<memberdata name="logicalfalse" type="property" display="LogicalFalse"/>' + ;
						'<memberdata name="logicaltrue" type="property" display="LogicalTrue"/>' + ;
						'<memberdata name="monthnames" type="property" display="MonthNames"/>' + ;
						'<memberdata name="multiplecursors" type="property" display="MultipleCursors"/>' + ;
						'<memberdata name="multiplecursorsnames" type="property" display="MultipleCursorsNames"/>' + ;
						'<memberdata name="namecontroller" type="property" display="NameController"/>' + ;
						'<memberdata name="newline" type="property" display="NewLine"/>' + ;
						'<memberdata name="nullvalue" type="property" display="NullValue"/>' + ;
						'<memberdata name="numberunmask" type="property" display="NumberUnmask"/>' + ;
						'<memberdata name="postmeridian" type="property" display="PostMeridian"/>' + ;
						'<memberdata name="regexpr" type="property" display="RegExpr"/>' + ;
						'<memberdata name="regexprclass" type="property" display="RegExprClass"/>' + ;
						'<memberdata name="regionalid" type="property" display="RegionalID"/>' + ;
						'<memberdata name="regionalidtype" type="property" display="RegionalIDType"/>' + ;
						'<memberdata name="regularexpressionscanner" type="property" display="RegularExpressionScanner"/>' + ;
						'<memberdata name="rowseparator" type="property" display="RowSeparator"/>' + ;
						'<memberdata name="rxboxedseparator" type="property" display="RXBoxedSeparator"/>' + ;
						'<memberdata name="rxdatepattern" type="property" display="RXDatePattern"/>' + ;
						'<memberdata name="rxdatereformatter" type="property" display="RXDateReformatter"/>' + ;
						'<memberdata name="rxdatetimepattern" type="property" display="RXDateTimePattern"/>' + ;
						'<memberdata name="rxdatetimereformatter" type="property" display="RXDateTimeReformatter"/>' + ;
						'<memberdata name="samplesize" type="property" display="SampleSize"/>' + ;
						'<memberdata name="setcodepage" type="property" display="SetCodepage"/>' + ;
						'<memberdata name="skiprows" type="property" display="SkipRows"/>' + ;
						'<memberdata name="thousandsseparator" type="property" display="ThousandsSeparator"/>' + ;
						'<memberdata name="transformednewline" type="property" display="TransformedNewLine"/>' + ;
						'<memberdata name="trimmer" type="property" display="Trimmer"/>' + ;
						'<memberdata name="utf" type="property" display="UTF"/>' + ;
						'<memberdata name="valuedelimiter" type="property" display="ValueDelimiter"/>' + ;
						'<memberdata name="valueseparator" type="property" display="ValueSeparator"/>' + ;
						'<memberdata name="workarea" type="property" display="WorkArea"/>' + ;
						'<memberdata name="appendtofile" type="method" display="AppendToFile"/>' + ;
						'<memberdata name="closefile" type="method" display="CloseFile"/>' + ;
						'<memberdata name="createfile" type="method" display="CreateFile"/>' + ;
						'<memberdata name="columntype" type="method" display="ColumnType"/>' + ;
						'<memberdata name="encodevalue" type="method" display="EncodeValue"/>' + ;
						'<memberdata name="getline" type="method" display="GetLine"/>' + ;
						'<memberdata name="openfile" type="method" display="OpenFile"/>' + ;
						'<memberdata name="processstep" type="method" display="ProcessStep"/>' + ;
						'<memberdata name="putline" type="method" display="PutLine"/>' + ;
						'<memberdata name="outputdate" type="method" display="OutputDate"/>' + ;
						'<memberdata name="outputlogical" type="method" display="OutputLogical"/>' + ;
						'<memberdata name="outputnumber" type="method" display="OutputNumber"/>' + ;
						'<memberdata name="outputtext" type="method" display="OutputText"/>' + ;
						'<memberdata name="preencodebinaryvalue" type="method" display="PreEncodeBinaryValue"/>' + ;
						'<memberdata name="restoredefaultproperties" type="method" display="RestoreDefaultProperties"/>' + ;
						'<memberdata name="scanbinary" type="method" display="ScanBinary"/>' + ;
						'<memberdata name="scandate" type="method" display="ScanDate"/>' + ;
						'<memberdata name="scanlogical" type="method" display="ScanLogical"/>' + ;
						'<memberdata name="scannumber" type="method" display="ScanNumber"/>' + ;
						'<memberdata name="scantext" type="method" display="ScanText"/>' + ;
						'<memberdata name="writebom" type="method" display="WriteBOM"/>' + ;
					'</VFPData>'

	* Init
	* attach a VFP name processor to the name controller
	PROCEDURE Init
		IF EMPTY(This.NameController.AttachProcessor("VFPNamer", "vfp-names.prg"))
			RETURN .F.	&& but fail instantiation if the processor could not be attached
		ENDIF

		This.NameController.SetProperty("VFPNamer", "AllowReserved", .F.)
		This.NameController.SetProperty("VFPNamer", "SafeFieldName", .T.)

		This.RegExpr = CREATEOBJECT(This.RegExprClass)		&& instantiate a regular expression engine

	ENDPROC

	* clean up, on exit
	PROCEDURE Destroy
		This.CloseFile()
	ENDPROC

	* EncodeValue (Unencoded)
	* encode the value, and protect it from ambiguity
	FUNCTION EncodeValue (Unencoded AS String) AS String

		LOCAL Encoded AS String

		* if requested, trim the value
		m.Encoded = IIF(This.Trimmer, ALLTRIM(m.Unencoded), m.Unencoded)
		* and transform newlines
		IF !ISNULL(This.NewLine)
			m.Encoded = STRTRAN(m.Encoded, This.TransformedNewLine, This.NewLine)
		ENDIF
		* double the delimiters, if present
		m.Encoded = STRTRAN(m.Encoded, This.ValueDelimiter, REPLICATE(This.ValueDelimiter, 2))
		* if the value includes the separator or end of line, surround the value with the value delimiter
		IF This.ValueSeparator $ m.Encoded OR This.RowSeparator $ m.Encoded
			m.Encoded = This.ValueDelimiter + m.Encoded + This.ValueDelimiter
		ENDIF

		RETURN m.Encoded

	ENDFUNC

	* PreEncodeBinaryValue (Unencoded)
	* prepare a Binary value for encoding
	FUNCTION PreEncodeBinaryValue (Unencoded AS String) AS String

		LOCAL Encoded AS String

		DO CASE
		CASE This.BinaryEncoding == "hex"
			m.Encoded = STRCONV("" + m.Unencoded, 15)
		CASE This.BinaryEncoding == "base64"
			m.Encoded = STRCONV("" + m.Unencoded, 13)
		CASE This.BinaryEncoding == "plain"
			m.Encoded = "" + m.Unencoded
		OTHERWISE
			m.Encoded = m.Unencoded
		ENDCASE

		RETURN m.Encoded

	ENDFUNC

	* OpenFile (Filename)
	* open a file and set its properties
	FUNCTION OpenFile (Filename AS String) AS Boolean

		SAFETHIS

		ASSERT VARTYPE(m.Filename) == "C" MESSAGE "String parameter expected."

		LOCAL BOM AS String
		LOCAL TempBuffer AS String

		This.CloseFile()

		TRY
			m.TempBuffer = FILETOSTR(m.Filename)
			STRCONV(m.TempBuffer, 9)
		CATCH
			m.TempBuffer = .NULL.
		ENDTRY

		This.HFile = FOPEN(m.Filename)
		IF This.HFile != -1

			* get the file length
			This.FileLength = FSEEK(This.HFile, 0, 2)

			* and now the encoding (ANSI or some form of UNICODE)
			FSEEK(This.HFile, 0, 0)
			m.BOM = FREAD(This.HFile, 2)

			DO CASE
			* UNICODE LE
			CASE m.BOM == BOM_UNICODE_16_LE
				This.UTF = 1
			* UNICODE BE
			CASE m.BOM == BOM_UNICODE_16_BE
				This.UTF = 2
			* UTF-8?
			CASE m.BOM == BOM_UTF8_START AND FREAD(This.HFile, 1) == BOM_UTF8_END
				This.UTF = 3
			* UTF-8 no BOM?
			CASE !ISNULL(m.TempBuffer) AND !(LEN(STRCONV(m.TempBuffer, 9)) == LEN(m.TempBuffer)) AND STRCONV(STRCONV(m.TempBuffer, 12), 10) == m.TempBuffer
				This.UTF = 4
				FSEEK(This.HFile, 0, 0)
			* leave the UTF property as it was set
			OTHERWISE
				FSEEK(This.HFile, 0, 0)
			ENDCASE

			* prepare an encoded row separator
			This._GetRowSeparator(m.TempBuffer)
			DO CASE
			CASE INLIST(This.UTF, 1, 2)		&& UNICODE
				This.EncodedRowSeparator = STRCONV(This.RowSeparator, 5)
				IF This.UTF == 2
					This.EncodedRowSeparator = This._SwapEndianess(This.EncodedRowSeparator)
				ENDIF
			CASE INLIST(This.UTF, 3, 4)		&& UTF-8
				This.EncodedRowSeparator = STRCONV(This.RowSeparator, 9)
			OTHERWISE
				This.EncodedRowSeparator = This.RowSeparator
			ENDCASE

			* where the read pointer is
			This.FilePosition = FSEEK(This.HFile, 0, 1)

		ENDIF

		RETURN This.HFile != -1

	ENDFUNC

	* CreateFile (Filename)
	* create a file
	FUNCTION CreateFile (Filename AS String) AS Boolean

		SAFETHIS

		ASSERT VARTYPE(m.Filename) == "C" MESSAGE "String parameter expected."

		This.CloseFile()

		This.HFile = FCREATE(m.Filename)
		IF This.HFile != -1

			* prepare a BOM
			This.WriteBOM()

		ENDIF

		RETURN This.HFile != -1

	ENDFUNC

	* AppendToFile (Filename)
	* open a file for appending
	FUNCTION AppendToFile (Filename AS String) AS Boolean

		SAFETHIS

		ASSERT VARTYPE(m.Filename) == "C" MESSAGE "String parameter expected."

		LOCAL ARRAY FileExist(1)

		IF ADIR(m.FileExist, m.Filename) == 0
			RETURN This.CreateFile(m.Filename)
		ENDIF

		This.CloseFile()

		This.HFile = FOPEN(m.Filename, 12)
		IF This.HFile != -1 AND FSEEK(This.HFile, 0, 2) == 0

			* prepare a BOM for an existing but empty file
			This.WriteBOM()

		ENDIF

		RETURN This.HFile != -1

	ENDFUNC

	* WriteBOM ()
	* write a BOM to a new or empty file
	PROCEDURE WriteBOM ()

		DO CASE
		* UNICODE LE
		CASE This.UTF == 1
			FWRITE(This.HFile, BOM_UNICODE_16_LE)
		* UNICODE BE
		CASE This.UTF == 2
			FWRITE(This.HFile, BOM_UNICODE_16_BE)
		* UTF-8?
		CASE This.UTF == 3
			FWRITE(This.HFile, BOM_UTF8)
		* for ANSI or no BOM, just let it be
		ENDCASE

	ENDPROC

	* GetLine()
	* get a line from the CSV file, row separator not included
	FUNCTION GetLine () AS String

		SAFETHIS

		LOCAL FileContents AS String
		LOCAL Conversion AS Integer
		LOCAL LinePart AS String
		LOCAL EndOfLineFound AS Logical

		* signal end of file
		IF FEOF(This.HFile)
			This.FilePosition = This.FileLength
			RETURN .NULL.
		ENDIF

		* get the current position
		This.FilePosition = FSEEK(This.HFile, 0, 1)
		
		* read a line from the file stream
		m.FileContents = ""
		m.EndOfLineFound = .F.
		m.LinePart = FREAD(This.HFile, 8192)
		DO WHILE ! m.EndOfLineFound
			IF RIGHT(m.LinePart, 1) $ This.EncodedRowSeparator AND ! FEOF(This.HFile)
				m.LinePart = m.LinePart + FREAD(This.HFile, LEN(This.EncodedRowSeparator))
			ENDIF
			IF This.EncodedRowSeparator $ m.LinePart
				m.LinePart = LEFT(m.LinePart, AT(This.EncodedRowSeparator, m.LinePart) - 1)
				m.EndOfLineFound = .T.
			ELSE
				m.EndOfLineFound = FEOF(This.HFile)
			ENDIF
			m.FileContents = m.FileContents + m.LinePart
			IF ! m.EndOfLineFound
				m.LinePart = FREAD(This.HFile, 8192)
			ENDIF
		ENDDO

		This.FilePosition = FSEEK(This.HFile, MIN(This.FilePosition + LEN(m.FileContents) + LEN(This.EncodedRowSeparator), This.FileLength), 0)

		* unencode the UNICODE transformation, if needed
		DO CASE
		CASE This.UTF = 1
			* for UNICODE LE, set the conversion
			m.Conversion = 6

		CASE This.UTF = 2
			* for UNICODE BE, swap little and big endians
			m.FileContents = This._SwapEndianess(m.FileContents)
			* the characters are now little endians, so convert them
			m.Conversion = 6

		CASE INLIST(This.UTF, 3, 4)
			* for UTF-8, use the full string
			m.Conversion = 11

		OTHERWISE
			m.Conversion = 0

		ENDCASE

		IF m.Conversion != 0
			IF This.RegionalID != 0
				m.FileContents = STRCONV(m.FileContents, m.Conversion, This.RegionalID, This.RegionalIDType)
			ELSE
				m.FileContents = STRCONV(m.FileContents, m.Conversion)
			ENDIF
			IF BITAND(This.ConversionFlags, CSVP_CF_DBCSTOSINGLE) != 0
				m.FileContents = STRCONV(m.FileContents, 2)
			ENDIF
		ENDIF

		RETURN m.FileContents

	ENDFUNC

	* GetLineContents()
	* get the contents of a logical CSV line (which may spread for several actual lines)
	FUNCTION GetLineContents () AS Collection

		SAFETHIS

		LOCAL Contents AS Collection
		LOCAL FileContents AS String
		LOCAL ARRAY ColumnsBuffer(1)
		LOCAL ColumnText AS String
		LOCAL ColLineIndex AS Integer, CharIndex AS Integer, EscapeIndex AS Integer
		LOCAL Pending AS String
		LOCAL IsDelimited AS Boolean
		LOCAL InsideDelimiters AS Boolean
		LOCAL TrailDelimiters AS Integer
		LOCAL LenDelimiters AS Integer

		m.Contents = CREATEOBJECT("Collection")

		m.FileContents = This.GetLine()
		* get the separator, if it's not set yet
		This._GetSeparator(m.FileContents)

		* preprocess boxed data
		IF This.BoxedData
			* ignore line if it is a separator
			This.RegExpr.Pattern = This.RXBoxedSeparator
			DO WHILE ! ISNULL(m.FileContents)
				IF This.RegExpr.Test(m.FileContents)
					m.FileContents = This.GetLine()
				ELSE
					EXIT
				ENDIF
			ENDDO
			* if reached end of file, return an empty line
			IF ISNULL(m.FileContents)
				RETURN m.Contents
			ENDIF
			* remove box left and right delimiters
			IF ! EMPTY(This.BoxedRowDelimiters)
				m.LenDelimiters = LEN(This.BoxedRowDelimiters) / 2
				IF LEFT(m.FileContents, m.LenDelimiters) == LEFT(This.BoxedRowDelimiters, m.LenDelimiters)
					m.FileContents = SUBSTR(m.FileContents, m.LenDelimiters + 1)
				ENDIF
				IF RIGHT(m.FileContents, m.LenDelimiters) == RIGHT(This.BoxedRowDelimiters, m.LenDelimiters)
					m.FileContents = LEFT(m.FileContents, LEN(m.FileContents) - m.LenDelimiters)
				ENDIF
			ENDIF
		ENDIF

		* if a delimiter was set, values can be delimited
		m.IsDelimited = LEN(NVL(This.ValueDelimiter, "")) > 0
		m.InsideDelimiters = .F.
		m.Pending = ""

		DO WHILE !ISNULL(m.FileContents)

			* get a crude separation
			ALINES(m.ColumnsBuffer, m.FileContents, 2, This.ValueSeparator)
			m.ColLineIndex = 1

			* while there is column to look into
			DO WHILE m.ColLineIndex <= ALEN(m.ColumnsBuffer)

				* the (partial or complete) value from the CSV field
				m.ColumnText = m.ColumnsBuffer(m.ColLineIndex)
				* for escaped text, verify if there is a broken escaped sequence at the end
				IF LEN(This.EscapeChar) == 1 AND This.EscapeChar $ m.ColumnText
					m.CharIndex = 1
					DO WHILE m.CharIndex < LEN(m.ColumnText)
						IF SUBSTR(m.ColumnText, m.CharIndex, 1) == This.EscapeChar
							m.CharIndex = m.CharIndex + 1
						ENDIF
						m.CharIndex = m.CharIndex + 1
					ENDDO
					IF m.CharIndex > LEN(m.ColumnText)		&& this means that we broke the line at a EscapeChar + ValueSeparator sequence
						* restore the sequence and continue
						m.Pending = m.Pending + m.ColumnText + This.ValueSeparator
						LOOP
					ENDIF
				ENDIF
				* if it includes transformed newlines, change them back into real newlines
				IF ! ISNULL(This.NewLine) AND ! LEFT(This.NewLine, 1) == This.EscapeChar
					m.ColumnText = STRTRAN(m.ColumnText, This.NewLine, This.TransformedNewLine)
				ENDIF
				* add it to the fetched value
				m.Pending = m.Pending + m.ColumnText

				* found a delimited field?
				IF m.IsDelimited AND LEFT(m.Pending, LEN(This.ValueDelimiter)) == This.ValueDelimiter

					m.InsideDelimiters = .T.

					m.EscapeIndex = 0
					IF LEN(This.EscapeChar) == 1 AND This.EscapeChar $ m.Pending
						m.CharIndex = AT(This.EscapeChar, m.Pending)
						DO WHILE m.CharIndex < LEN(m.Pending)
							* locate the last escape sequence
							IF SUBSTR(m.Pending, m.CharIndex, 1) == This.EscapeChar
								m.EscapeIndex = m.CharIndex
								m.CharIndex = m.CharIndex + 1
							ENDIF
							m.CharIndex = m.CharIndex + 1
						ENDDO
					ENDIF

					m.TrailDelimiters = 0
					* check the case where the field may end wth a bunch of delimiters...
					IF LEN(m.Pending) > 1 AND m.EscapeIndex < LEN(m.Pending) - 2
						DO WHILE RIGHT(m.ColumnText, LEN(This.ValueDelimiter)) == This.ValueDelimiter
							m.TrailDelimiters = m.TrailDelimiters + 1
							m.ColumnText = LEFT(m.ColumnText, LEN(m.ColumnText) - LEN(This.ValueDelimiter))
						ENDDO
					ENDIF

					DO CASE
					* empty delimited field..
					CASE EMPTY(m.ColumnText) AND m.TrailDelimiters = 2
						m.Pending = ""
						m.InsideDelimiters = .F.

					* if the field ended with a delimiter
					CASE RIGHT(m.Pending, LEN(This.ValueDelimiter)) == This.ValueDelimiter AND ;
							((m.TrailDelimiters / 2) != INT(m.TrailDelimiters / 2) OR m.EscapeIndex == LEN(m.Pending) - 2)
						* remove the delimiters from the column data, at the beginning and at the end of the field
						m.Pending = SUBSTR(m.Pending, LEN(This.ValueDelimiter) + 1, LEN(m.Pending) - (LEN(This.ValueDelimiter) + 1))
						* and also in the middle, unless there are escape sequences
						IF m.EscapeIndex > 0
							m.CharIndex = 1
							DO WHILE m.CharIndex < LEN(m.Pending)
								IF SUBSTR(m.Pending, m.CharIndex, 1) == This.EscapeChar
									IF ! ISNULL(This.NewLine) AND This.NewLine == SUBSTR(m.Pending, m.CharIndex, 2)
										m.Pending = STUFF(m.Pending, m.CharIndex, 2, This.TransformedNewLine)
									ELSE
										m.Pending = STUFF(m.Pending, m.CharIndex, 1, '')
									ENDIF
								ENDIF
								m.CharIndex = m.CharIndex + 1
							ENDDO
						ELSE
							m.Pending = STRTRAN(m.Pending, REPLICATE(This.ValueDelimiter, 2), This.ValueDelimiter)
						ENDIF
						m.InsideDelimiters = .F.

					OTHERWISE
						* if not, it was a separator that broke the columns, so add it
						IF m.ColLineIndex < ALEN(m.ColumnsBuffer)
							m.Pending = m.Pending + This.ValueSeparator
						ENDIF
						* and continue to fill the current data column from the next CSV column
						m.ColLineIndex = m.ColLineIndex + 1
						LOOP
					ENDCASE
				ENDIF

				* fetch more columns if the last one was completely fetched...
				IF m.ColLineIndex <= ALEN(m.ColumnsBuffer) AND !m.InsideDelimiters
					IF BITAND(This.InTrimmer, 0x01) != 0
						m.Pending = LTRIM(m.Pending)
					ENDIF
					IF BITAND(This.InTrimmer, 0x02) != 0
						m.Pending = RTRIM(m.Pending)
					ENDIF
					m.Contents.Add(m.Pending)
					m.Pending = ""
				ENDIF
				m.ColLineIndex = m.ColLineIndex + 1
			ENDDO

			* if the last column was not completely read, we will try with the next line
			IF m.InsideDelimiters

				m.Pending = m.Pending + This.RowSeparator
				m.FileContents = This.GetLine()

			ELSE

				EXIT		&& done, the logical CSV line was completely read

			ENDIF

		ENDDO

		* the contents of each column is stored in the collection items
		RETURN m.Contents

	ENDFUNC

	* PutLine()
	* put a line into the CSV file
	FUNCTION PutLine (Contents AS String) AS Boolean

		SAFETHIS

		LOCAL FileContents AS String
		LOCAL CharIndex AS Integer
		LOCAL TempChar AS Character

		* the line ends with a row separator
		m.FileContents = m.Contents + This.RowSeparator
		* prepare a UNICODE conversion, if necessary
		IF This.UTF != 0
			m.FileContents = STRCONV(m.FileContents, 1)
		ENDIF

		DO CASE
		* UNICODE 16 bits?
		CASE INLIST(This.UTF, 1, 2)
			* convert to UNICODE
			IF This.RegionalID != 0
				m.FileContents = STRCONV(m.FileContents, 5, This.RegionalID, This.RegionalIDType)
			ELSE
				m.FileContents = STRCONV(m.FileContents, 5)
			ENDIF

			IF This.UTF = 2		&& UNICODE BE? Exchange high order with low order bytes
				m.FileContents = This._SwapEndianess(m.FileContents)
			ENDIF

		* UFT-8?
		CASE INLIST(This.UTF, 3, 4)
			* convert to UTF-8
			IF This.RegionalID != 0
				m.FileContents = STRCONV(m.FileContents, 9, This.RegionalID, This.RegionalIDType)
			ELSE
				m.FileContents = STRCONV(m.FileContents, 9)
			ENDIF
		ENDCASE

		* write the line
		RETURN FWRITE(This.HFile, m.FileContents) = LEN(m.FileContents)

	ENDFUNC

	* CloseFile()
	* close the open CSV file
	PROCEDURE CloseFile

		SAFETHIS

		IF This.HFile != -1
			FCLOSE(This.HFile)
			STORE - 1 TO This.HFile, This.FileLength, This.FilePosition
		ENDIF

	ENDPROC

	* ColumnType (CursornName, ColumnName)
	* calculate a field data type
	PROTECTED FUNCTION ColumnType (CursorName AS String, ColumnName AS String) AS String

		LOCAL ColumnType AS String
		LOCAL SampleSize AS Integer
		LOCAL NumberValue AS Number
		LOCAL ARRAY AdHoc(1)
		LOCAL UseRX AS Logical

		SELECT (m.CursorName)

		* Memo if max length of column is greater than 254
		SELECT MAX(LEN(NVL(EVALUATE(m.ColumnName), ""))) FROM (m.CursorName) INTO ARRAY AdHoc
		IF m.AdHoc > MAXCHARSIZE
			RETURN "M"
		ENDIF
		* Varchar(10) if all rows are empty or null
		IF m.AdHoc = 0
			RETURN "V10"
		ENDIF

		m.SampleSize = This.SampleSize
		* if any value is not Datetime
		m.ColumnType = "T"
		m.UseRX = "T" $ This.RegularExpressionScanner
		* auto-detect pattern, if needed
		IF ! m.UseRX AND ISNULL(This.DateTimePattern)
			This._GetAutoDatePattern(m.ColumnName, .T.)
		ENDIF
		SCAN FOR !(ISNULL(EVALUATE(m.ColumnName)) OR (ISNULL(This.NullValue) AND EVALUATE(m.ColumnName) == "")) AND m.SampleSize >= 0
			IF ISNULL(This.ScanDate(EVALUATE(m.ColumnName), .T., m.UseRX))
				* check if Date
				m.ColumnType = "D"
				EXIT
			ENDIF
			m.SampleSize = m.SampleSize - IIF(m.SampleSize > 1, 1, IIF(m.SampleSize = 1, 2, 0))
		ENDSCAN
		IF m.ColumnType == "T"
			RETURN m.ColumnType
		ENDIF

		m.SampleSize = This.SampleSize
		m.UseRX = "D" $ This.RegularExpressionScanner
		* auto-detect pattern, if needed
		IF ! m.UseRX AND ISNULL(This.DatePattern)
			This._GetAutoDatePattern(m.ColumnName)
		ENDIF
		* if any value is not Date
		SCAN FOR !(ISNULL(EVALUATE(m.ColumnName)) OR (ISNULL(This.NullValue) AND EVALUATE(m.ColumnName) == "")) AND m.SampleSize >= 0
			IF ISNULL(This.ScanDate(EVALUATE(m.ColumnName), .F., m.UseRX))
				* check if logical
				m.ColumnType = "L"
				EXIT
			ENDIF
			m.SampleSize = m.SampleSize - IIF(m.SampleSize > 1, 1, IIF(m.SampleSize = 1, 2, 0))
		ENDSCAN
		IF m.ColumnType == "D"
			RETURN m.ColumnType
		ENDIF

		m.SampleSize = This.SampleSize
		* if any value is not Logical
		SCAN FOR !(ISNULL(EVALUATE(m.ColumnName)) OR (ISNULL(This.NullValue) AND EVALUATE(m.ColumnName) == "")) AND m.SampleSize >= 0
			IF ISNULL(This.ScanLogical(EVALUATE(m.ColumnName)))
				* check if Integer
				m.ColumnType = "I"
				EXIT
			ENDIF
			m.SampleSize = m.SampleSize - IIF(m.SampleSize > 1, 1, IIF(m.SampleSize = 1, 2, 0))
		ENDSCAN
		IF m.ColumnType == "L"
			RETURN m.ColumnType
		ENDIF

		m.SampleSize = This.SampleSize
		* if any value is not Number
		SCAN FOR !(ISNULL(EVALUATE(m.ColumnName)) OR (ISNULL(This.NullValue) AND EVALUATE(m.ColumnName) == "")) AND m.SampleSize >= 0
			m.NumberValue = This.ScanNumber(EVALUATE(m.ColumnName))
			IF ISNULL(m.NumberValue)
				* it is a character
				m.ColumnType = "V"
				EXIT
			ENDIF
			* but, if Number, check if Integer or Double
			IF m.ColumnType == "I" AND (m.NumberValue != INT(m.NumberValue) OR ABS(m.NumberValue) > 2147483647)
				m.ColumnType = "B"
			ENDIF
			m.SampleSize = m.SampleSize - IIF(m.SampleSize > 1, 1, IIF(m.SampleSize = 1, 2, 0))
		ENDSCAN
		IF m.ColumnType $ "IB"
			RETURN m.ColumnType
		ENDIF

		* every other types failed, use the max length of the character field and set a Varchar() with it
		RETURN m.ColumnType + LTRIM(STR(m.AdHoc))

	ENDFUNC

	* ScanNumber (Source)
	* scan a string and check if it represents a number
	FUNCTION ScanNumber (Source AS String) AS Number

		SAFETHIS

		ASSERT VARTYPE(m.Source) $ "CX" ;
			MESSAGE "String parameter expected."

		LOCAL NoThousandsSource AS String
		LOCAL CleanSource AS String
		LOCAL CleanSource2 AS String
		LOCAL Symbols AS String

		IF ISNULL(m.Source)
			RETURN .NULL.
		ENDIF

		* remove thousands separators, according to setting
		m.NoThousandsSource = IIF(ISNULL(This.ThousandsSeparator), m.Source, CHRTRAN(m.Source, This.ThousandsSeparator, ""))
		* unmask to numeric digits, according to setting
		IF This.NumberUnmask
			m.NoThousandsSource = CHRTRAN(m.NoThousandsSource, CHRTRAN(m.NoThousandsSource, "-0123456789" + This.DecimalPoint, ""), "")
		ENDIF
		IF TYPE(CHRTRAN(m.NoThousandsSource, This.DecimalPoint, ".")) != "N"
			RETURN .NULL.
		ENDIF

		m.CleanSource = ALLTRIM(m.NoThousandsSource)
		m.CleanSource2 = SUBSTR(m.CleanSource, 2)
		m.Symbols = CHRTRAN(m.CleanSource, "0123456789+-eE" + This.DecimalPoint, "")
		IF LEN(m.Symbols) > 0 OR ;
				("-" $ m.CleanSource2 AND ATC("e", m.CleanSource) != AT("-", m.CleanSource2)) OR ;
				("+" $ m.CleanSource2 AND ATC("e", m.CleanSource) != AT("+", m.CleanSource2))
			RETURN .NULL.
		ENDIF
		
		RETURN VAL(CHRTRAN(m.NoThousandsSource, This.DecimalPoint, SET("Point")))

	ENDFUNC

	* OutputNumber (Source)
	* output a number
	FUNCTION OutputNumber (Source AS Number) AS String

		SAFETHIS

		ASSERT VARTYPE(m.Source) $ "NX" ;
			MESSAGE "Number parameter expected."

		LOCAL Output AS String
		LOCAL PostDecimal AS String
		LOCAL PreDecimal AS Number

		IF ISNULL(m.Source)
			RETURN NVL(This.NullValue, "")
		ENDIF

		m.Output = CHRTRAN(TRANSFORM(m.Source), SET("Point"), This.DecimalPoint) 
		IF ISNULL(This.ThousandsSeparator) OR ATC("e", m.Output) != 0 OR ABS(m.Source) < 1000
			RETURN ALLTRIM(m.Output)
		ENDIF

		IF This.DecimalPoint $ m.Output
			m.PreDecimal = VAL(LEFT(m.Output, AT(This.DecimalPoint, m.Output) - 1))
			m.PostDecimal = SUBSTR(m.Output, AT(This.DecimalPoint, m.Output))
		ELSE
			m.PreDecimal = m.Source
			m.PostDecimal = ""
		ENDIF

		RETURN ALLTRIM(CHRTRAN(TRANSFORM(m.PreDecimal, REPLICATE("###,", 10) + "###"), SET("Separator"), This.ThousandsSeparator)) + m.PostDecimal
		
	ENDFUNC

	* ScanLogical (Source)
	* scan a string and check if it represents a logical value
	FUNCTION ScanLogical (Source AS String) AS Boolean

		SAFETHIS

		ASSERT VARTYPE(m.Source) $ "CX" ;
			MESSAGE "String parameter expected."

		DO CASE
		CASE ISNULL(m.Source)
			RETURN .NULL.
		CASE UPPER(m.Source) == This.LogicalFalse
			RETURN .F.
		CASE UPPER(m.Source) == This.LogicalTrue
			RETURN .T.
		OTHERWISE
			RETURN .NULL.
		ENDCASE

	ENDFUNC

	* OutputLogical (Source)
	* output a logical value
	FUNCTION OutputLogical (Source AS Boolean) AS String

		SAFETHIS

		ASSERT VARTYPE(m.Source) $ "LX" ;
			MESSAGE "Logical parameter expected."

		DO CASE
		CASE ISNULL(m.Source)
			RETURN NVL(This.NullValue, "")
		CASE m.Source
			RETURN NVL(This.LogicalTrue, "True")
		OTHERWISE
			RETURN NVL(This.LogicalFalse, "False")
		ENDCASE

	ENDFUNC

	* ScanDate (Source[, IsTime])
	* scan a string and check if it represents a date, against a defined pattern (return .NULL. if no date or datetime, as modelled)
	FUNCTION ScanDate (Source AS String, IsTime AS Boolean, UseRegularExpression AS Logical) AS DateOrDatetime

		SAFETHIS

		ASSERT VARTYPE(m.Source) $ "CX" AND VARTYPE(m.IsTime) == "L" ;
			MESSAGE "String and boolean parameters expected."

		IF ISNULL(m.Source)
			RETURN .NULL.
		ENDIF

		* the result
		LOCAL Result AS DateOrDatetime

		* if scanning uses a regular expression
		IF m.UseRegularExpression

			TRY
				* try to get a datetime
				IF m.IsTime
					This.RegExpr.Pattern = This.RXDateTimePattern
					m.Result = EVALUATE(This.RegExpr.Replace(m.Source, This.RXDateTimeReformatter))
					IF VARTYPE(m.Result) != "T" OR EMPTY(m.Result)
						m.Result = .NULL.
					ENDIF
				* or a date
				ELSE
					This.RegExpr.Pattern = This.RXDatePattern
					m.Result = EVALUATE(This.RegExpr.Replace(m.Source, This.RXDateReformatter))
					IF VARTYPE(m.Result) != "D" OR EMPTY(m.Result)
						m.Result = .NULL.
					ENDIF
				ENDIF
			CATCH
				m.Result = .NULL.
			ENDTRY

			RETURN m.Result
		ENDIF

		* the pattern, as being checked
		LOCAL Pattern AS String
		LOCAL ChPattern AS Character

		* the source, as being scanned
		LOCAL Scanned AS String
		LOCAL ChSource AS Character
		LOCAL ScanPart AS String

		* date and time parts
		LOCAL IsPart AS Boolean
		LOCAL PartYear, PartMonth, PartDay, PartHour, PartMinute, PartSeconds AS Integer
		LOCAL PartMeridian AS Boolean

		* add hours to 12 Hours format
		LOCAL AddHours AS Integer

		* convert time to UTC
		LOCAL UTCOffset AS Integer

		m.Pattern = IIF(m.IsTime, This.DateTimePattern, This.DatePattern)
		IF ISNULL(m.Pattern)
			IF ALEN(This.AutoDatePatterns) >= This.ColumnNumber AND ! EMPTY(This.AutoDatePatterns[This.ColumnNumber])
				m.Pattern = This.AutoDatePatterns[This.ColumnNumber]
			ELSE
				RETURN .NULL.
			ENDIF
		ENDIF

		STORE - 1 TO m.PartYear, m.PartMonth, m.PartDay
		STORE 0 TO m.PartHour, m.PartMinute, m.PartSeconds
		m.PartMeridian = .F.
		m.AddHours = 0
		m.UTCOffset = .NULL.

		m.Scanned = m.Source

		* while the pattern has not reached the end
		DO WHILE LEN(m.Pattern) > 0

			m.ChSource = LEFT(m.Scanned, 1)

			m.IsPart = .F.
			m.ChPattern = LEFT(m.Pattern, 1)

			* found a pattern part
			IF m.ChPattern == "%"
				* store it, to process next
				m.Pattern = SUBSTR(m.Pattern, 2)
				m.ChPattern = LEFT(m.Pattern, 1)
				m.IsPart = .T.
			ENDIF
			m.Pattern = SUBSTR(m.Pattern, 2)

			DO CASE
			* if not a pattern part, source and literal characters in the pattern must match
			CASE !m.IsPart
				IF !(m.ChSource == m.ChPattern)
					RETURN .NULL.
				ENDIF
				m.Scanned = SUBSTR(m.Scanned, 2)

			* %% = %
			CASE m.ChPattern == "%"
				IF !m.ChSource == "%"
					RETURN .NULL.
				ENDIF
				m.Scanned = SUBSTR(m.Scanned, 2)

			OTHERWISE

				DO CASE
				* a digit sets a part with fixed length (for instance, %4Y)
				CASE ISDIGIT(m.ChPattern)
					m.ScanPart = LEFT(m.Scanned, VAL(m.ChPattern))
					m.Scanned = SUBSTR(m.Scanned, VAL(m.ChPattern) + 1)
					m.ChPattern = LEFT(m.Pattern, 1)
					m.Pattern = SUBSTR(m.Pattern, 2)

				* for contiguous pattern parts, skip characters to be scanned depending on part type
				CASE LEFT(m.Pattern, 1) == "%"
					m.ScanPart = ""
					DO CASE
					* numeric parts
					CASE m.ChPattern $ "YMDhms"
						DO WHILE ISDIGIT(LEFT(m.Scanned, 1))
							m.ScanPart = m.ScanPart + LEFT(m.Scanned, 1)
							m.Scanned = SUBSTR(m.Scanned, 2)
						ENDDO
					* text parts
					CASE m.ChPattern == "N"
						DO WHILE !ISDIGIT(LEFT(m.Scanned, 1)) AND !EMPTY(m.Scanned)
							m.ScanPart = m.ScanPart + LEFT(m.Scanned, 1)
							m.Scanned = SUBSTR(m.Scanned, 2)
						ENDDO
					* meridian parts
					CASE m.ChPattern == "p"
						m.ScanPart = LEFT(m.Scanned, LEN(This.AnteMeridian))
						m.Scanned = SUBSTR(m.Scanned, LEN(This.AnteMeridian) + 1)
					* UTC offset part
					CASE m.ChPattern == "U"
						IF LEFT(m.Scanned, 1) == "Z"
							m.ScanPart = "+00:00"
							m.Scanned = SUBSTR(m.Scanned, 2)
						ELSE
							m.ScanPart = LEFT(m.Scanned, 6)
							m.Scanned = SUBSTR(m.Scanned, 7)
						ENDIF
					* just advance one character....
					OTHERWISE
						m.ScanPart = LEFT(m.Scanned, 1)
						m.Scanned = SUBSTR(m.Scanned, 2)
					ENDCASE

				OTHERWISE
					* if not fixed or contiguous, the part ends at the next literal character (or end of source string)
					m.ScanPart = STREXTRACT(m.Scanned, "", LEFT(m.Pattern, 1), 1, 2)
					m.Scanned = SUBSTR(m.Scanned, LEN(m.ScanPart) + 1)
				ENDCASE

				DO CASE
				* %Y = year
				CASE m.ChPattern == "Y"
					m.PartYear = VAL(m.ScanPart)

				* %M = month number
				CASE m.ChPattern == "M"
					m.PartMonth = VAL(m.ScanPart)

				* %N = month name
				CASE m.ChPattern == "N"
					m.PartMonth = VAL(STREXTRACT(This.MonthNames, m.ScanPart + ":", ":", 1, 3))

				* %D = day
				CASE m.ChPattern == "D"
					m.PartDay = VAL(m.ScanPart)

				* %h = hours
				CASE m.ChPattern == "h"
					m.PartHour = VAL(m.ScanPart)

				* %m = minutes
				CASE m.ChPattern == "m"
					m.PartMinute = VAL(m.ScanPart)

				* %s = seconds
				CASE m.ChPattern == "s"
					m.PartSeconds = VAL(m.ScanPart)

				* %p = meridian signature
				CASE m.ChPattern == "p"
					m.PartMeridian = .T.
					IF m.ScanPart == This.AnteMeridian
						m.AddHours = 0
					ELSE
						IF m.ScanPart == This.PostMeridian
							m.AddHours = 12
						ELSE
							RETURN .NULL.
						ENDIF
					ENDIF

				* %U = UTC offset
				CASE m.ChPattern == "U"
					IF ! ISNULL(m.UTCOffset) OR "*" $ m.ScanPart OR ! LEFT(m.ScanPart, 1) $ "+-" OR CHRTRAN(SUBSTR(m.ScanPart, 2), "0123456789", "**********") != "**:**"
						RETURN .NULL.
					ENDIF
					m.UTCOffset = VAL(SUBSTR(m.ScanPart, 2, 2)) * 3600 + VAL(RIGHT(m.ScanPart, 2)) * 60
					IF LEFT(m.ScanPart, 1) == "-"
						m.UTCOffset = -m.UTCOffset
					ENDIF

				* %? = ignore
				CASE m.ChPattern == "?"
					* just ignore

				* %X = ignore till the end
				CASE m.ChPattern == "X"
					STORE "" TO m.Pattern, m.Scanned

				* wrong pattern, return .NULL.
				OTHERWISE
					RETURN .NULL.
				ENDCASE
			ENDCASE

		ENDDO

		* something left to scan?
		IF LEN(m.Scanned) > 0
			RETURN .NULL.
		ENDIF

		* try to return a date or a datetime
		TRY
			IF !m.IsTime
				m.Result = DATE(m.PartYear + This.CenturyYears, m.PartMonth, m.PartDay)
			ELSE
				IF m.PartMeridian
					IF m.AddHours = 0 AND m.PartHour = 12
						m.PartHour = 0
					ELSE
						m.PartHour = m.PartHour + m.AddHours
					ENDIF
				ENDIF
				m.Result = DATETIME(m.PartYear + This.CenturyYears, m.PartMonth, m.PartDay, m.PartHour, m.PartMinute, m.PartSeconds)
				IF ! ISNULL(m.UTCOffset)
					m.Result = m.Result - m.UTCOffset
				ENDIF
			ENDIF
		CATCH
			* the parts could not evaluate to a date or a datetime
			m.Result = .NULL.
		ENDTRY

		RETURN m.Result

	ENDFUNC

	* OutputDate (Source)
	* output a date or datetime
	FUNCTION OutputDate (Source AS DateOrDatetime) AS String

		SAFETHIS

		ASSERT VARTYPE(m.Source) $ "DTX" ;
			MESSAGE "Date or Datetime parameter expected."

		IF ISNULL(m.Source)
			RETURN NVL(This.NullValue, "")
		ENDIF

		IF EMPTY(m.Source)
			RETURN ""
		ENDIF

		* the pattern, as being checked
		LOCAL Pattern AS String
		LOCAL ChPattern AS Character

		* date and time parts
		LOCAL IsPart AS Boolean
		LOCAL Mask AS String
		LOCAL DatePart AS Integer
		LOCAL PartMeridian AS Boolean

		* the result
		LOCAL Result AS String
		LOCAL ResultAltPM AS String
		LOCAL PM AS Boolean
		LOCAL Added AS String
		LOCAL AddedHours AS Boolean

		m.Pattern = IIF(VARTYPE(m.Source) == "T", This.DateTimePattern, This.DatePattern)
		m.PartMeridian = .F.
		m.AddHours = 0

		m.Result = ""
		m.ResultAltPM = .NULL.
		m.PM = .F.

		* while the pattern has not reached the end
		DO WHILE LEN(m.Pattern) > 0

			m.AddedHours = .F.

			m.IsPart = .F.
			m.ChPattern = LEFT(m.Pattern, 1)

			* found a pattern part
			IF m.ChPattern == "%"
				* store it, to process next
				m.Pattern = SUBSTR(m.Pattern, 2)
				m.ChPattern = LEFT(m.Pattern, 1)
				m.IsPart = .T.
			ENDIF
			m.Pattern = SUBSTR(m.Pattern, 2)

			DO CASE

			* if not a pattern part, output the character in the pattern
			CASE !m.IsPart
				m.Added = m.ChPattern

			* %% = %
			CASE m.ChPattern == "%"
				m.Added = "%"

			OTHERWISE

				* a digit sets a part with fixed length (for instance, %4Y)
				IF ISDIGIT(m.ChPattern)
					m.Mask = "@L " + REPLICATE("9", VAL(m.ChPattern))
					m.ChPattern = LEFT(m.Pattern, 1)
					m.Pattern = SUBSTR(m.Pattern, 2)
				ELSE
					m.Mask = ""
				ENDIF

				DO CASE
				* %Y = year
				CASE m.ChPattern == "Y"
					m.DatePart = YEAR(m.Source) - This.CenturyYears

				* %M = month number
				CASE m.ChPattern == "M"
					m.DatePart = MONTH(m.Source)

				* %N = month name
				CASE m.ChPattern == "N"
					m.DatePart = -1
					m.Added = STREXTRACT(":" + This.MonthNames + ":", ":", ":", MONTH(m.Source) * 2 - 1) 

				* %D = day
				CASE m.ChPattern == "D"
					m.DatePart = DAY(m.Source)

				* %h = hours
				CASE m.ChPattern == "h"
					m.DatePart = HOUR(m.Source)
					IF m.DatePart >= 12 AND ISNULL(m.ResultAltPM)
						m.ResultAltPM = m.Result
						m.PM = .T.
						m.AddedHours = .T.
					ENDIF

				* %m = minutes
				CASE m.ChPattern == "m"
					m.DatePart = MINUTE(m.Source)

				* %s = seconds
				CASE m.ChPattern == "s"
					m.DatePart = SEC(m.Source)

				* %p = meridian signature
				CASE m.ChPattern == "p"
					m.DatePart = -1
					IF m.PM
						m.Added = This.PostMeridian
						m.Result = m.ResultAltPM
						m.ResultAltPM = .NULL.
					ELSE
						m.Added = This.AnteMeridian
					ENDIF

				* %U = UTC offset, always assume 0
				CASE m.ChPattern == "U"
					m.DatePart = 0
					m.Mask = "@RL +99:99"

				* %? = ignore
				CASE m.ChPattern == "?"
					* just ignore
					m.DatePart = -1
					m.Added = ""

				* %X = ignore till the end
				CASE m.ChPattern == "X"
					* just ignore
					m.DatePart = -1
					m.Added = ""
					m.Pattern = ""

				* wrong pattern, return .NULL.
				OTHERWISE
					RETURN .NULL.
				ENDCASE

				* construct the date part, if it wasn't already set
				IF m.DatePart != -1
					IF m.AddedHours
						m.DatePart = m.DatePart - 12
					ENDIF
					IF EMPTY(m.Mask)
						m.Added = LTRIM(STR(m.DatePart, 4, 0))
					ELSE
						m.Added = TRANSFORM(m.DatePart, m.Mask)
					ENDIF
				ENDIF

			ENDCASE

			* add to the result and, if active, to the alternative PM result
			m.Result = m.Result + m.Added
			IF !ISNULL(m.ResultAltPM)
				m.ResultAltPM = m.ResultAltPM + m.Added
			ENDIF

		ENDDO

		RETURN m.Result

	ENDFUNC

	* ScanBinary (Source)
	* scan an encoded string and check if it's a valid encoded Blob
	FUNCTION ScanBinary (Source AS String) AS Blob

		SAFETHIS

		ASSERT VARTYPE(m.Source) $ "CX" ;
			MESSAGE "String parameter expected."

		LOCAL Decoded AS String
		LOCAL Success AS Boolean

		DO CASE
		CASE ISNULL(m.Source)
			RETURN .NULL.
		CASE This.BinaryEncoding == "hex"
			m.Decoded = STRCONV(m.Source, 16)
			m.Success = STRCONV(m.Decoded, 15) == UPPER(m.Source)
		CASE This.BinaryEncoding == "base64"
			m.Decoded = STRCONV(m.Source, 14)
			m.Success = STRCONV(m.Decoded, 13) == m.Source
		OTHERWISE
			m.Decoded = m.Source
			m.Success = .T.
		ENDCASE

		RETURN IIF(m.Success, CAST(m.Decoded AS Blob), .NULL.)

	ENDFUNC

	* ScanText (Source)
	* scan a text
	FUNCTION ScanText (Source AS String) AS String

		RETURN m.Source

	ENDFUNC

	* OutputText (Source)
	* output a string
	FUNCTION OutputText (Source AS String) AS String

		RETURN m.Source

	ENDFUNC

	* ProcessStep (Phase, Done, ToDo)
	* a event signaling a step on the CSV import processing
	PROCEDURE ProcessStep (Phase AS Integer, Done AS Number, ToDo AS Number)
	ENDPROC

	* RestoreDefaultProperties ()
	* reset the properties values to their default
	PROCEDURE RestoreDefaultProperties

		SAFETHIS

		LOCAL ARRAY Properties(1)
		LOCAL PropertyName AS String, RestorePropertyName AS String
		LOCAL PropertyIndex AS Integer
		LOCAL ArrayName AS String
		LOCAL ItemIndex AS Integer
		LOCAL ItemRestored
		LOCAL Restore AS CSVProcessor

		* default values will come from a new instance
		m.Restore = CREATEOBJECT(This.Class)

		* go through all non-base class properties
		FOR m.PropertyIndex = 1 TO AMEMBERS(m.Properties, m.Restore, 0, "U")

			m.PropertyName = m.Properties(m.PropertyIndex)
			m.RestorePropertyName = "m.Restore." + m.PropertyName

			* if not an array,
			IF TYPE(m.RestorePropertyName, 1) != "A"
				* just fetch the value
				STORE EVALUATE(m.RestorePropertyName) TO ("This." + m.PropertyName)
			ELSE
				* otherwise, redimension it and fetch individual elements
				m.ArrayName = "This." + m.PropertyName
				DIMENSION &ArrayName.(ALEN(SUBSTR(m.RestorePropertyName, 3)))
				FOR m.ItemIndex = 1 TO ALEN(SUBSTR(m.RestorePropertyName, 3))
					STORE EVALUATE(m.RestorePropertyName + "(" + TRANSFORM(m.ItemIndex) + ")") ;
						TO (m.ArrayName + "(" + TRANSFORM(m.ItemIndex) + ")")
				ENDFOR
			ENDIF
		ENDFOR

		* what was done to arrays, repeat with collections
		FOR m.PropertyIndex = 1 TO m.Restore.ControlCount
			IF m.Restore.Controls(m.PropertyIndex).BaseClass == "Collection"
				This.Controls(m.PropertyIndex).Remove(-1)
				FOR EACH m.ItemRestored IN m.Restore.Controls(m.PropertyIndex)
					This.Controls(m.PropertyIndex).Add(m.ItemRestored)
				ENDFOR
			ENDIF
		ENDFOR

	ENDPROC

	* get a name for the import cursor
	PROTECTED FUNCTION _GetCursorName (BaseName AS String, CursorIndex AS Integer, IsTarget AS Boolean) AS String

		LOCAL ExpIndex AS Integer
		LOCAL CursorName AS String
		LOCAL ImporterPrefix AS String

		m.ImporterPrefix = IIF(m.IsTarget, "", "_")

		m.ExpIndex = 1
		m.CursorName = TEXTMERGE("<<m.ImporterPrefix>><<m.BaseName>>_<<INT(m.CursorIndex)>>")
		DO WHILE USED(m.CursorName)
			m.CursorName = TEXTMERGE("<<m.ImporterPrefix>><<m.BaseName>>_<<INT(m.CursorIndex)>>_<<INT(m.ExpIndex)>>")
			m.ExpIndex = m.ExpIndex + 1
		ENDDO

		RETURN m.CursorName
	ENDFUNC

	* create a cursor / table
	PROTECTED FUNCTION _CreateCursor (CursorName AS String, CursorStructure AS Array, IsTable AS Logical)

		DO CASE
		CASE !m.IsTable AND (!This.SetCodepage OR This.RegionalIDType != 1)
			CREATE CURSOR (m.CursorName) FROM ARRAY CursorStructure
		CASE !m.IsTable
			CREATE CURSOR (m.CursorName) CODEPAGE = (This.RegionalID) FROM ARRAY CursorStructure
		CASE !This.SetCodepage OR This.RegionalIDType != 1
			CREATE TABLE (m.CursorName) FROM ARRAY CursorStructure
		OTHERWISE
			CREATE TABLE (m.CursorName) CODEPAGE = (This.RegionalID) FROM ARRAY CursorStructure
		ENDCASE

	ENDFUNC

	* set the separator, if not given
	PROTECTED FUNCTION _GetSeparator (FirstLine AS String)

		LOCAL ValueSeparators AS String
		LOCAL VSIndex AS Integer
		LOCAL VSIndexFound AS Integer
		LOCAL Previous AS Integer
		LOCAL Current AS Integer

		IF ISNULL(This.ValueSeparator)

			* defaults to ","
			m.ValueSeparators = ",;" + 0h09
			m.VSIndexFound = 1
			m.Previous = 0

			IF !ISNULL(m.FirstLine)
				* find the most frequent of possible separators that are found in first line
				FOR m.VSIndex = 1 TO LEN(m.ValueSeparators)
					m.Current = OCCURS(SUBSTR(m.ValueSeparators, m.VSIndex, 1), m.FirstLine)
					IF m.Current > m.Previous
						m.VSIndexFound = m.VSIndex
						m.Previous = m.Current
					ENDIF
				ENDFOR
			ENDIF

			* that's the one that will be set
			This.ValueSeparator = SUBSTR(m.ValueSeparators, m.VSIndexFound, 1)
		ENDIF

	ENDFUNC

	* set the row separator, if not given
	PROTECTED FUNCTION _GetRowSeparator (FileContents AS String)

		LOCAL SampleContents AS String
		LOCAL ARRAY RowSeparators[5]
		LOCAL RSIndex AS Integer
		LOCAL RSIndexFound AS Integer

		IF ISNULL(This.RowSeparator)		&& if not given

			IF ! ISNULL(m.FileContents)

				m.SampleContents = LEFT(m.FileContents, 2048)
				m.RowSeparators[1] = 0h0d0a
				* check also for CR+LF under UNICODE encodings
				m.RowSeparators[2] = 0h0d000a00
				m.RowSeparators[3] = 0h000d000a
				* check for CR, only
				m.RowSeparators[4] = 0h0d
				* check for LF, only
				m.RowSeparators[5] = 0h0a
				m.RSIndexFound = 1

				FOR m.RSIndex = 1 TO ALEN(m.RowSeparators)
					IF OCCURS(m.RowSeparators[m.RSIndex], m.SampleContents) > 1
						m.RSIndexFound = m.RSIndex
						EXIT
					ENDIF
				ENDFOR

				* make sure the separator is given in its unencoded form
				This.RowSeparator = "" + CHRTRAN(m.RowSeparators[m.RSIndexFound], 0h00, 0h)
			ELSE
				* fallback, in case the file contents is not available
				This.RowSeparator = "" + 0h0d0a
			ENDIF
		ENDIF

	ENDFUNC

	* try to detect a date or datetime pattern automatically, for the cases none are given
	PROTECTED PROCEDURE _GetAutoDatePattern (ColumnName AS String, IsTime AS Logical)

		LOCAL DateSeparator AS String
		LOCAL PartValue AS Number, PartIndex AS Integer, TimePartFirst AS Logical, WithSeconds AS Logical, WithUTCOffset AS Logical
		LOCAL AutoPattern AS String, AutoTimePattern AS String
		LOCAL ARRAY DayMonthYear[3]
		LOCAL Source AS String, SourceDate AS String

		* the pattern will be linked to the column
		IF ALEN(This.AutoDatePatterns) < This.ColumnNumber
			DIMENSION This.AutoDatePatterns[This.ColumnNumber]
		ENDIF
		This.AutoDatePatterns[This.ColumnNumber] = ""

		m.DateSeparator = ""
		STORE 0 TO m.DayMonthYear
		m.TimePartFirst = .NULL.
		m.WithSeconds = .NULL.
		m.WithUTCOffset = .NULL.

		* go once through the import cursor, trying to find a pattern, or giving up if not found
		SCAN FOR ! ISNULL(EVALUATE(m.ColumnName)) OR (ISNULL(This.NullValue) AND EVALUATE(m.ColumnName) == "")
			m.Source = EVALUATE(m.ColumnName)
			IF ! EMPTY(m.Source)
				* decide which date separator
				IF EMPTY(m.DateSeparator)
					DO CASE
					CASE "/" $ m.Source
						m.DateSeparator = "/"
					CASE "-" $ m.Source
						m.DateSeparator = "-"
					CASE "." $ m.Source
						m.DateSeparator = "."
					OTHERWISE
						RETURN	&& pattern not detected
					ENDCASE
				ENDIF
				* decide if time part comes before or after the date part
				IF m.IsTime AND ISNULL(m.TimePartFirst)
					m.TimePartFirst = AT(":", m.Source) < AT(m.DateSeparator, m.Source)
					IF ! m.TimePartFirst
						m.WithUTCOffset = LEFT(RIGHT(m.Source, 6), 1) $ "+-"
					ELSE
						m.WithUTCOffset = .F.
					ENDIF
				ENDIF
				* give up as soon as possible
				IF LEN(CHRTRAN(m.Source, m.DateSeparator + "0123456789" + IIF(m.IsTime, ":+- ", ""), "")) > 0 ;
						OR OCCURS(m.DateSeparator, m.Source) != 2 ;
						OR (m.IsTime AND ! BETWEEN(OCCURS(":", m.Source), 1, 2 + IIF(m.WithUTCOffset, 1, 0)))
					RETURN
				ENDIF
				IF m.IsTime
					m.SourceDate = ALLTRIM(GETWORDNUM(m.Source, IIF(m.TimePartFirst, 2, 1), " "))
					m.Source = ALLTRIM(GETWORDNUM(m.Source, IIF(m.TimePartFirst, 1, 2), " "))
				ELSE
					m.SourceDate = m.Source
				ENDIF
				* store the max of each date part
				FOR m.PartIndex = 1 TO 3
					m.PartValue = VAL(GETWORDNUM(m.SourceDate, m.PartIndex, m.DateSeparator))
					IF m.PartValue == 0
						RETURN
					ENDIF
					m.DayMonthYear[m.PartIndex] = MAX(m.PartValue, m.DayMonthYear[m.PartIndex])
				ENDFOR
				IF m.IsTime
					* decide if time part has seconds
					IF ISNULL(m.WithSeconds)
						m.WithSeconds = OCCURS(":", m.Source) == IIF(m.WithUTCOffset, 3, 2)
					ENDIF
					* give up when not formatted as time
					IF m.WithSeconds
						IF m.WithUTCOffset AND ! SUBSTR(m.Source, 9, 1) $ "+-"
							RETURN
						ENDIF
						IF m.Source != TRANSFORM(CHRTRAN(m.Source, ": " + IIF(m.WithUTCOffset, "+-", ""), ""), "@RL 99:99:99" + IIF(m.WithUTCOffset, SUBSTR(m.Source, 9, 1) + "99:99", ""))
							RETURN
						ENDIF
					ELSE
						IF m.WithUTCOffset AND ! SUBSTR(m.Source, 6, 1) $ "+-"
							RETURN
						ENDIF
						IF m.Source != TRANSFORM(CHRTRAN(m.Source, ": " + IIF(m.WithUTCOffset, "+-", ""), ""), "@RL 99:99" + IIF(m.WithUTCOffset, SUBSTR(m.Source, 6, 1) + "99:99", ""))
							RETURN
						ENDIF
					ENDIF
					* give up if hours and minutes and seconds and UTC offset are out of bounds
					IF ! BETWEEN(LEFT(m.Source, 2), "00", "23") ;
							OR ! BETWEEN(SUBSTR(m.Source, 4, 2), "00", "59") ;
							OR (m.WithSeconds AND ! BETWEEN(SUBSTR(m.Source, 7, 2), "00", "59")) ;
							OR (m.WithUTCOffset AND ! BETWEEN(RIGHT(m.Source, 2), "00", "59")) ;
							OR (m.WithUTCOffset AND ! BETWEEN(SUBSTR(m.Source, 7 + IIF(m.WithSeconds, 3, 0), 2), "00", "12"))
						RETURN
					ENDIF
				ENDIF
			ENDIF
		ENDSCAN

		* check if date part is valid (YMD, MDY, or DMY)
		DO CASE
		CASE m.DayMonthYear[1] > 31 AND m.DayMonthYear[2] <= 12 AND m.DayMonthYear[3] <= 31
			m.AutoPattern = "%Y" + m.DateSeparator + "%M" + m.DateSeparator + "%D"
		CASE m.DayMonthYear[3] > 31
			IF m.DayMonthYear[1] <= 12
				IF m.DayMonthYear[2] <= 31
					m.AutoPattern = "%M" + m.DateSeparator + "%D" + m.DateSeparator + "%Y"
				ELSE
					RETURN
				ENDIF
			ELSE
				IF m.DayMonthYear[1] <= 31 AND m.DayMonthYear[2] <= 12
					m.AutoPattern = "%D" + m.DateSeparator + "%M" + m.DateSeparator + "%Y"
				ELSE
					RETURN
				ENDIF
			ENDIF
		OTHERWISE
			RETURN
		ENDCASE

		* place the time part before or after the date pattern
		IF m.IsTime
			m.AutoTimePattern = "%2h:%2m"
			IF m.WithSeconds
				m.AutoTimePattern = m.AutoTimePattern + ":%2s"
			ENDIF
			IF m.TimePartFirst
				m.AutoPattern = m.AutoTimePattern + " " + m.AutoPattern
			ELSE
				m.AutoPattern = m.AutoPattern + " " + m.AutoTimePattern + IIF(m.WithUTCOffset, "%U", "")
			ENDIF
		ENDIF

		* a date pattern was found, set it for the column
		This.AutoDatePatterns[This.ColumnNumber] = m.AutoPattern

	ENDPROC

	* swap UNICODE endianess
	PROTECTED FUNCTION _SwapEndianess (Source AS String) AS String

		LOCAL Swapped AS String
		LOCAL Swapping AS Character
		LOCAL CharIndex AS Integer

		m.Swapped = ""
		FOR m.CharIndex = 1 TO LEN(m.Source) STEP 2
			m.Swapping = SUBSTR(m.Source, m.CharIndex, 2)
			m.Swapped = m.Swapped + RIGHT(m.Swapping, 1) + LEFT(m.Swapping, 1)
		ENDFOR

		RETURN m.Swapped

	ENDFUNC

	* set regex for boxed data separator
	PROTECTED FUNCTION BoxedSeparator_assign (BoxS AS String)

		This.BoxedSeparator = m.BoxS

		This.RXBoxedSeparator = ;
				TEXTMERGE("^[\<<LEFT(m.BoxS, 1)>>][\<<SUBSTR(m.BoxS, 2, 1)>>]+([\<<SUBSTR(m.BoxS, 3, 1)>>][\<<SUBSTR(m.BoxS, 4, 1)>>]+)*[\<<RIGHT(m.BoxS, 1)>>]{1}$")

	ENDFUNC

	* set the regular expression engine class
	PROTECTED FUNCTION RegExprClass_assign (RXClass AS String)

		This.RegExprClass = m.RXClass

		* reset the regular express engine object
		This.RegExpr = CREATEOBJECT(m.RXClass)

	ENDFUNC

ENDDEFINE
