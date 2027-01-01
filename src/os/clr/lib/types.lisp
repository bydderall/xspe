;;;; types.lisp - every type of the base class library: its base, its interfaces and its fields.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The names, the bases and the public shapes are ECMA-335 IV and ECMA TR/84's, and the .NET API reference's
;;;; (learn.microsoft.com/dotnet/api) for what is newer. The fields that are not public are this library's own. The
;;;; types stand before every body, since a body names a type by its number (decl.lisp).

(in-package :os.clr)

;;; ---- the roots --------------------------------------------------------------------------------------------------

(defclr-type "System.Object" ())
(defclr-type "System.ValueType" (:flags (:abstract)))
(defclr-type "System.Enum" (:parent "System.ValueType" :flags (:abstract) :ifaces ("System.IComparable" "System.IFormattable")))
(defclr-type "System.Void" (:flags (:value :sealed)))

(defclr-type "System.IComparable" (:flags (:interface :abstract)))
(defclr-type "System.IComparable`1" (:flags (:interface :abstract) :variance (:in)))
(defclr-type "System.IEquatable`1" (:flags (:interface :abstract)))
(defclr-type "System.IFormattable" (:flags (:interface :abstract)))
(defclr-type "System.ISpanFormattable" (:flags (:interface :abstract) :ifaces ("System.IFormattable")))
(defclr-type "System.IFormatProvider" (:flags (:interface :abstract)))
(defclr-type "System.IDisposable" (:flags (:interface :abstract)))
(defclr-type "System.ICloneable" (:flags (:interface :abstract)))
(defclr-type "System.Collections.IEnumerator" (:flags (:interface :abstract)))
(defclr-type "System.Collections.IEnumerable" (:flags (:interface :abstract)))
(defclr-type "System.Collections.ICollection" (:flags (:interface :abstract) :ifaces ("System.Collections.IEnumerable")))
(defclr-type "System.Collections.IList" (:flags (:interface :abstract) :ifaces ("System.Collections.ICollection")))
(defclr-type "System.Collections.IDictionary" (:flags (:interface :abstract) :ifaces ("System.Collections.ICollection")))
(defclr-type "System.Collections.IComparer" (:flags (:interface :abstract)))
(defclr-type "System.Collections.IEqualityComparer" (:flags (:interface :abstract)))
(defclr-type "System.Collections.Generic.IEnumerator`1"
    (:flags (:interface :abstract) :variance (:out) :ifaces ("System.IDisposable" "System.Collections.IEnumerator")))
(defclr-type "System.Collections.Generic.IEnumerable`1"
    (:flags (:interface :abstract) :variance (:out) :ifaces ("System.Collections.IEnumerable")))
(defclr-type "System.Collections.Generic.IReadOnlyCollection`1"
    (:flags (:interface :abstract) :variance (:out) :ifaces ((:inst "System.Collections.Generic.IEnumerable`1" (:var 0)))))
(defclr-type "System.Collections.Generic.IReadOnlyList`1"
    (:flags (:interface :abstract) :variance (:out)
     :ifaces ((:inst "System.Collections.Generic.IReadOnlyCollection`1" (:var 0)))))
(defclr-type "System.Collections.Generic.ICollection`1"
    (:flags (:interface :abstract) :ifaces ((:inst "System.Collections.Generic.IEnumerable`1" (:var 0)))))
(defclr-type "System.Collections.Generic.IList`1"
    (:flags (:interface :abstract) :ifaces ((:inst "System.Collections.Generic.ICollection`1" (:var 0)))))
(defclr-type "System.Collections.Generic.ISet`1"
    (:flags (:interface :abstract) :ifaces ((:inst "System.Collections.Generic.ICollection`1" (:var 0)))))
(defclr-type "System.Collections.Generic.KeyValuePair`2" (:flags (:value :sealed)) ("key" (:var 0)) ("value" (:var 1)))
(defclr-type "System.Collections.Generic.IDictionary`2"
    (:flags (:interface :abstract)
     :ifaces ((:inst "System.Collections.Generic.ICollection`1"
                     (:inst "System.Collections.Generic.KeyValuePair`2" (:var 0) (:var 1))))))
(defclr-type "System.Collections.Generic.IReadOnlyDictionary`2"
    (:flags (:interface :abstract)
     :ifaces ((:inst "System.Collections.Generic.IReadOnlyCollection`1"
                     (:inst "System.Collections.Generic.KeyValuePair`2" (:var 0) (:var 1))))))
(defclr-type "System.Collections.Generic.IComparer`1" (:flags (:interface :abstract) :variance (:in)))
(defclr-type "System.Collections.Generic.IEqualityComparer`1" (:flags (:interface :abstract) :variance (:in)))

;;; ---- the primitives (II.23.1.16) --------------------------------------------------------------------------------

(defmacro defclr-prims (&rest prims)
  `(progn ,@(loop for (name type . statics) in prims
                  collect `(defclr-type ,name
                               (:flags (:value :sealed)
                                :ifaces ("System.IComparable" (:inst "System.IComparable`1" ,type)
                                         (:inst "System.IEquatable`1" ,type)
                                         ,@(unless (member type '(:bool)) '("System.IFormattable"))))
                             ("m_value" ,type) ,@statics))))
(defclr-prims ("System.Boolean" :bool ("TrueString" :string :static) ("FalseString" :string :static))
  ("System.Char" :char) ("System.SByte" :i1) ("System.Byte" :u1) ("System.Int16" :i2) ("System.UInt16" :u2)
  ("System.Int32" :i4) ("System.UInt32" :u4) ("System.Int64" :i8) ("System.UInt64" :u8)
  ("System.Single" :r4) ("System.Double" :r8)
  ("System.IntPtr" :i ("Zero" :i :static)) ("System.UIntPtr" :u ("Zero" :u :static)))

(defclr-type "System.String"
    (:flags (:sealed)
     :ifaces ("System.IComparable" (:inst "System.IComparable`1" :string) (:inst "System.IEquatable`1" :string)
              "System.ICloneable" (:inst "System.Collections.Generic.IEnumerable`1" :char)))
  ("Empty" :string :static))

(defclr-type "System.Array"
    (:flags (:abstract) :ifaces ("System.ICloneable" "System.Collections.IList")))
(defclr-type "System.SZArray`1"
    (:parent "System.Array" :flags (:sealed)
     :ifaces ((:inst "System.Collections.Generic.IList`1" (:var 0))
              (:inst "System.Collections.Generic.IReadOnlyList`1" (:var 0)))))
(defclr-type "System.MDArray`1" (:parent "System.Array" :flags (:sealed)))
(defclr-type "System.ArrayEnumerator`1"
    (:flags (:sealed) :ifaces ((:inst "System.Collections.Generic.IEnumerator`1" (:var 0))))
  ("_array" :object) ("_index" :i4))

(defclr-type "System.Nullable`1" (:flags (:value :sealed :nullable)) ("hasValue" :bool) ("value" (:var 0)))
(defclr-type "System.TypedReference" (:flags (:value :sealed :byref-like)) ("_value" :i) ("_type" :i))
(defclr-type "System.Delegate" (:flags (:abstract) :ifaces ("System.ICloneable"))
  ("_target" :object) ("_method" :u8) ("_next" :object) ("_native" :u8))
(defclr-type "System.MulticastDelegate" (:parent "System.Delegate" :flags (:abstract)))
(defclr-type "System.Attribute" (:flags (:abstract)))
(defclr-type "System.Span`1" (:flags (:value :sealed :byref-like)) ("_reference" (:ref (:var 0))) ("_length" :i4))
(defclr-type "System.ReadOnlySpan`1" (:flags (:value :sealed :byref-like)) ("_reference" (:ref (:var 0))) ("_length" :i4))
(defclr-type "System.Index" (:flags (:value :sealed)) ("_value" :i4))
(defclr-type "System.Range" (:flags (:value :sealed)) ("_start" "System.Index") ("_end" "System.Index"))

;;; ---- delegate types ---------------------------------------------------------------------------------------------

(defmacro defclr-funcs (most)
  "Action`1 to Action`MOST and Func`1 to Func`MOST+1"
  (flet ((args (n) (loop for i below n collect (list (intern (format nil "A~D" i) :os.clr) (list :var i)))))
    `(progn
       ,@(loop for n from 1 to most
               collect `(defclr-delegate ,(format nil "System.Action`~D" n) ,(args n) :void ,(loop repeat n collect :in)))
       ,@(loop for n from 0 to most
               collect `(defclr-delegate ,(format nil "System.Func`~D" (+ n 1)) ,(args n) (:var ,n)
                                         ,(append (loop repeat n collect :in) (list :out)))))))
(defclr-delegate "System.Action" () :void)
(defclr-funcs 8)
(defclr-delegate "System.Predicate`1" ((obj (:var 0))) :bool (:in))
(defclr-delegate "System.Comparison`1" ((x (:var 0)) (y (:var 0))) :i4 (:in))
(defclr-delegate "System.Converter`2" ((input (:var 0))) (:var 1) (:in :out))
(defclr-type "System.EventArgs" () ("Empty" "System.EventArgs" :static))
(defclr-delegate "System.EventHandler" ((sender :object) (e "System.EventArgs")) :void)
(defclr-delegate "System.EventHandler`1" ((sender :object) (e (:var 0))) :void)
(defclr-delegate "System.Threading.ThreadStart" () :void)
(defclr-delegate "System.Threading.ParameterizedThreadStart" ((obj :object)) :void)
(defclr-delegate "System.Threading.WaitCallback" ((state :object)) :void)

;;; ---- enumerations -----------------------------------------------------------------------------------------------

(defclr-enum "System.StringComparison" :i4 ("CurrentCulture" 0) ("CurrentCultureIgnoreCase" 1) ("InvariantCulture" 2)
  ("InvariantCultureIgnoreCase" 3) ("Ordinal" 4) ("OrdinalIgnoreCase" 5))
(defclr-enum "System.StringSplitOptions" :i4 ("None" 0) ("RemoveEmptyEntries" 1) ("TrimEntries" 2))
(defclr-enum "System.MidpointRounding" :i4 ("ToEven" 0) ("AwayFromZero" 1) ("ToZero" 2) ("ToNegativeInfinity" 3)
  ("ToPositiveInfinity" 4))
(defclr-enum "System.Globalization.NumberStyles" :i4 ("None" 0) ("AllowLeadingWhite" 1) ("AllowTrailingWhite" 2)
  ("AllowLeadingSign" 4) ("Integer" 7) ("AllowTrailingSign" 8) ("AllowParentheses" 16) ("AllowDecimalPoint" 32)
  ("AllowThousands" 64) ("Number" 111) ("AllowExponent" 128) ("Float" 167) ("AllowCurrencySymbol" 256)
  ("Currency" 383) ("Any" 511) ("AllowHexSpecifier" 512) ("HexNumber" 515))
(defclr-enum "System.DayOfWeek" :i4 ("Sunday" 0) ("Monday" 1) ("Tuesday" 2) ("Wednesday" 3) ("Thursday" 4) ("Friday" 5)
  ("Saturday" 6))
(defclr-enum "System.DateTimeKind" :i4 ("Unspecified" 0) ("Utc" 1) ("Local" 2))
(defclr-enum "System.Reflection.BindingFlags" :i4 ("Default" 0) ("IgnoreCase" 1) ("DeclaredOnly" 2) ("Instance" 4)
  ("Static" 8) ("Public" 16) ("NonPublic" 32) ("FlattenHierarchy" 64))
(defclr-enum "System.Runtime.InteropServices.GCHandleType" :i4 ("Weak" 0) ("WeakTrackResurrection" 1) ("Normal" 2)
  ("Pinned" 3))
(defclr-enum "System.Threading.Tasks.TaskStatus" :i4 ("Created" 0) ("WaitingForActivation" 1) ("WaitingToRun" 2)
  ("Running" 3) ("WaitingForChildrenToComplete" 4) ("RanToCompletion" 5) ("Canceled" 6) ("Faulted" 7))
(defclr-enum "System.ConsoleColor" :i4 ("Black" 0) ("DarkBlue" 1) ("DarkGreen" 2) ("DarkCyan" 3) ("DarkRed" 4)
  ("DarkMagenta" 5) ("DarkYellow" 6) ("Gray" 7) ("DarkGray" 8) ("Blue" 9) ("Green" 10) ("Cyan" 11) ("Red" 12)
  ("Magenta" 13) ("Yellow" 14) ("White" 15))

;;; ---- exceptions -------------------------------------------------------------------------------------------------

(defclr-type "System.Exception" ()
  ("_message" :string) ("_innerException" "System.Exception") ("_stackTrace" :string) ("_hresult" :i4)
  ("_source" :string) ("_helpLink" :string))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *exc-types*
    ;; (name base message (field type)...): each has the three constructors that the .NET design rules ask for
    '(("System.SystemException" "System.Exception" "System error.")
      ("System.ApplicationException" "System.Exception" "Error in the application.")
      ("System.ArgumentException" "System.SystemException" "Value does not fall within the expected range."
       ("_paramName" :string))
      ("System.ArgumentNullException" "System.ArgumentException" "Value cannot be null.")
      ("System.ArgumentOutOfRangeException" "System.ArgumentException"
       "Specified argument was out of the range of valid values.")
      ("System.ArithmeticException" "System.SystemException" "Overflow or underflow in the arithmetic operation.")
      ("System.DivideByZeroException" "System.ArithmeticException" "Attempted to divide by zero.")
      ("System.OverflowException" "System.ArithmeticException" "Arithmetic operation resulted in an overflow.")
      ("System.ArrayTypeMismatchException" "System.SystemException"
       "Attempted to access an element as a type incompatible with the array.")
      ("System.IndexOutOfRangeException" "System.SystemException" "Index was outside the bounds of the array.")
      ("System.InvalidCastException" "System.SystemException" "Specified cast is not valid.")
      ("System.FormatException" "System.SystemException" "One of the identified items was in an invalid format.")
      ("System.InvalidOperationException" "System.SystemException"
       "Operation is not valid due to the current state of the object.")
      ("System.ObjectDisposedException" "System.InvalidOperationException" "Cannot access a disposed object."
       ("_objectName" :string))
      ("System.NotImplementedException" "System.SystemException" "The method or operation is not implemented.")
      ("System.NotSupportedException" "System.SystemException" "Specified method is not supported.")
      ("System.PlatformNotSupportedException" "System.NotSupportedException"
       "Operation is not supported on this platform.")
      ("System.NullReferenceException" "System.SystemException" "Object reference not set to an instance of an object.")
      ("System.OutOfMemoryException" "System.SystemException"
       "Insufficient memory to continue the execution of the program.")
      ("System.RankException" "System.SystemException" "Attempted to operate on an array with the incorrect number of dimensions.")
      ("System.StackOverflowException" "System.SystemException" "Operation caused a stack overflow.")
      ("System.InvalidProgramException" "System.SystemException" "Common Language Runtime detected an invalid program.")
      ("System.TypeLoadException" "System.SystemException" "Failure has occurred while loading a type.")
      ("System.DllNotFoundException" "System.TypeLoadException" "Dll was not found.")
      ("System.EntryPointNotFoundException" "System.TypeLoadException" "Entry point was not found.")
      ("System.MemberAccessException" "System.SystemException" "Cannot access member.")
      ("System.MissingMemberException" "System.MemberAccessException" "Attempted to access a missing member.")
      ("System.MissingMethodException" "System.MissingMemberException" "Attempted to access a missing method.")
      ("System.MissingFieldException" "System.MissingMemberException" "Attempted to access a non-existing field.")
      ("System.TypeInitializationException" "System.SystemException" "The type initializer threw an exception."
       ("_typeName" :string))
      ("System.TimeoutException" "System.SystemException" "The operation has timed out.")
      ("System.OperationCanceledException" "System.SystemException" "The operation was canceled.")
      ("System.AggregateException" "System.Exception" "One or more errors occurred." ("_inner" (:array "System.Exception")))
      ("System.Collections.Generic.KeyNotFoundException" "System.SystemException"
       "The given key was not present in the dictionary.")
      ("System.IO.IOException" "System.SystemException" "I/O error occurred.")
      ("System.IO.FileNotFoundException" "System.IO.IOException" "Unable to find the specified file.")
      ("System.IO.EndOfStreamException" "System.IO.IOException" "Attempted to read past the end of the stream.")
      ("System.Threading.SynchronizationLockException" "System.SystemException"
       "Object synchronization method was called from an unsynchronized block of code.")
      ("System.Threading.ThreadStateException" "System.SystemException" "Thread was in an invalid state for the operation being executed.")
      ("System.Threading.Tasks.TaskCanceledException" "System.OperationCanceledException" "A task was canceled.")
      ("System.Reflection.TargetInvocationException" "System.ApplicationException"
       "Exception has been thrown by the target of an invocation.")
      ("System.Runtime.InteropServices.ExternalException" "System.SystemException" "External component has thrown an exception.")
      ("System.Runtime.InteropServices.COMException" "System.Runtime.InteropServices.ExternalException"
       "Error HRESULT E_FAIL has been returned from a call to a COM component.")
      ("System.Runtime.InteropServices.SEHException" "System.Runtime.InteropServices.ExternalException"
       "External component has thrown an exception."))))

(defmacro defclr-exception-types ()
  `(progn ,@(loop for (name base nil . fields) in *exc-types* collect `(defclr-type ,name (:parent ,base) ,@fields))))
(defclr-exception-types)

;;; ---- collections ------------------------------------------------------------------------------------------------

(defclr-type "System.Collections.Generic.List`1"
    (:ifaces ((:inst "System.Collections.Generic.IList`1" (:var 0))
              (:inst "System.Collections.Generic.IReadOnlyList`1" (:var 0))))
  ("_items" (:array (:var 0))) ("_size" :i4) ("_version" :i4))
(defclr-type "System.Collections.Generic.List`1+Enumerator"
    (:flags (:value :sealed) :ifaces ((:inst "System.Collections.Generic.IEnumerator`1" (:var 0))))
  ("_list" (:inst "System.Collections.Generic.List`1" (:var 0))) ("_index" :i4) ("_version" :i4) ("_current" (:var 0)))
(defclr-type "System.Collections.Generic.Dictionary`2"
    (:ifaces ((:inst "System.Collections.Generic.IDictionary`2" (:var 0) (:var 1))
              (:inst "System.Collections.Generic.IReadOnlyDictionary`2" (:var 0) (:var 1))))
  ("_buckets" (:array :i4)) ("_hashes" (:array :i4)) ("_next" (:array :i4)) ("_keys" (:array (:var 0)))
  ("_values" (:array (:var 1))) ("_count" :i4) ("_free" :i4) ("_freeCount" :i4) ("_version" :i4)
  ("_comparer" (:inst "System.Collections.Generic.IEqualityComparer`1" (:var 0))))
(defclr-type "System.Collections.Generic.Dictionary`2+Enumerator"
    (:flags (:value :sealed)
     :ifaces ((:inst "System.Collections.Generic.IEnumerator`1"
                     (:inst "System.Collections.Generic.KeyValuePair`2" (:var 0) (:var 1)))))
  ("_dictionary" (:inst "System.Collections.Generic.Dictionary`2" (:var 0) (:var 1))) ("_index" :i4) ("_version" :i4)
  ("_at" :i4))
(defclr-type "System.Collections.Generic.Dictionary`2+KeyCollection"
    (:flags (:sealed) :ifaces ((:inst "System.Collections.Generic.ICollection`1" (:var 0))
                               (:inst "System.Collections.Generic.IReadOnlyCollection`1" (:var 0))))
  ("_dictionary" (:inst "System.Collections.Generic.Dictionary`2" (:var 0) (:var 1))))
(defclr-type "System.Collections.Generic.Dictionary`2+ValueCollection"
    (:flags (:sealed) :ifaces ((:inst "System.Collections.Generic.ICollection`1" (:var 1))
                               (:inst "System.Collections.Generic.IReadOnlyCollection`1" (:var 1))))
  ("_dictionary" (:inst "System.Collections.Generic.Dictionary`2" (:var 0) (:var 1))))
(defclr-type "System.Collections.Generic.Dictionary`2+KeyCollection+Enumerator"
    (:flags (:value :sealed) :ifaces ((:inst "System.Collections.Generic.IEnumerator`1" (:var 0))))
  ("_dictionary" (:inst "System.Collections.Generic.Dictionary`2" (:var 0) (:var 1))) ("_index" :i4) ("_version" :i4)
  ("_at" :i4))
(defclr-type "System.Collections.Generic.Dictionary`2+ValueCollection+Enumerator"
    (:flags (:value :sealed) :ifaces ((:inst "System.Collections.Generic.IEnumerator`1" (:var 1))))
  ("_dictionary" (:inst "System.Collections.Generic.Dictionary`2" (:var 0) (:var 1))) ("_index" :i4) ("_version" :i4)
  ("_at" :i4))
(defclr-type "System.Collections.Generic.HashSet`1"
    (:ifaces ((:inst "System.Collections.Generic.ISet`1" (:var 0))
              (:inst "System.Collections.Generic.IReadOnlyCollection`1" (:var 0))))
  ("_d" (:inst "System.Collections.Generic.Dictionary`2" (:var 0) :bool)))
(defclr-type "System.Collections.Generic.HashSet`1+Enumerator"
    (:flags (:value :sealed) :ifaces ((:inst "System.Collections.Generic.IEnumerator`1" (:var 0))))
  ("_d" (:inst "System.Collections.Generic.Dictionary`2" (:var 0) :bool)) ("_index" :i4) ("_version" :i4) ("_at" :i4))
(defclr-type "System.Collections.Generic.Stack`1"
    (:ifaces ((:inst "System.Collections.Generic.IReadOnlyCollection`1" (:var 0))))
  ("_items" (:array (:var 0))) ("_size" :i4) ("_version" :i4))
(defclr-type "System.Collections.Generic.Queue`1"
    (:ifaces ((:inst "System.Collections.Generic.IReadOnlyCollection`1" (:var 0))))
  ("_items" (:array (:var 0))) ("_head" :i4) ("_size" :i4) ("_version" :i4))
(defclr-type "System.Collections.Generic.Stack`1+Enumerator"
    (:flags (:value :sealed) :ifaces ((:inst "System.Collections.Generic.IEnumerator`1" (:var 0))))
  ("_array" (:array (:var 0))) ("_index" :i4))
(defclr-type "System.Collections.Generic.Queue`1+Enumerator"
    (:flags (:value :sealed) :ifaces ((:inst "System.Collections.Generic.IEnumerator`1" (:var 0))))
  ("_array" (:array (:var 0))) ("_index" :i4))
(defclr-type "System.Collections.Generic.EqualityComparer`1"
    (:ifaces ((:inst "System.Collections.Generic.IEqualityComparer`1" (:var 0)))))
(defclr-type "System.Collections.Generic.Comparer`1"
    (:ifaces ((:inst "System.Collections.Generic.IComparer`1" (:var 0)) "System.Collections.IComparer"))
  ("_comparison" (:inst "System.Comparison`1" (:var 0))))

;;; ---- text, console, time ----------------------------------------------------------------------------------------

(defclr-type "System.Text.StringBuilder" (:flags (:sealed)) ("_chars" (:array :char)) ("_length" :i4))
(defclr-type "System.Text.Encoding" () ("_codePage" :i4) ("_mark" :bool))
(defclr-type "System.Text.UTF8Encoding" (:parent "System.Text.Encoding"))
(defclr-type "System.Text.UnicodeEncoding" (:parent "System.Text.Encoding"))
(defclr-type "System.Text.ASCIIEncoding" (:parent "System.Text.Encoding"))
(defclr-type "System.Globalization.CultureInfo" (:ifaces ("System.IFormatProvider")) ("_name" :string))
(defclr-type "System.Globalization.NumberFormatInfo" (:flags (:sealed) :ifaces ("System.IFormatProvider")) ("_unused" :i4))
(defclr-type "System.IO.TextWriter" (:flags (:abstract) :ifaces ("System.IDisposable")))
(defclr-type "System.IO.ConsoleWriter" (:parent "System.IO.TextWriter" :flags (:sealed)) ("_stream" :i4))
(defclr-type "System.IO.StringWriter" (:parent "System.IO.TextWriter") ("_sb" "System.Text.StringBuilder"))
(defclr-type "System.IO.File" (:flags (:abstract :sealed)))
(defclr-type "System.IO.Path" (:flags (:abstract :sealed)))
(defclr-type "System.Console" (:flags (:abstract :sealed))
  ("_line" (:array :u1) :static) ("_at" :i4 :static) ("_filled" :i4 :static) ("_out" "System.IO.TextWriter" :static)
  ("_error" "System.IO.TextWriter" :static))
(defclr-type "System.Runtime.CompilerServices.DefaultInterpolatedStringHandler" (:flags (:value :sealed :byref-like))
  ("_sb" "System.Text.StringBuilder"))
(defclr-type "System.TimeSpan"
    (:flags (:value :sealed) :ifaces ((:inst "System.IComparable`1" "System.TimeSpan") (:inst "System.IEquatable`1" "System.TimeSpan")))
  ("_ticks" :i8) ("Zero" "System.TimeSpan" :static) ("MinValue" "System.TimeSpan" :static) ("MaxValue" "System.TimeSpan" :static))
(defclr-type "System.DateTime"
    (:flags (:value :sealed) :ifaces ((:inst "System.IComparable`1" "System.DateTime") (:inst "System.IEquatable`1" "System.DateTime")))
  ("_ticks" :i8) ("_kind" :i4) ("MinValue" "System.DateTime" :static) ("MaxValue" "System.DateTime" :static)
  ("UnixEpoch" "System.DateTime" :static))
(defclr-type "System.Diagnostics.Stopwatch" () ("_elapsed" :i8) ("_started" :i8) ("_running" :bool)
  ("Frequency" :i8 :static) ("IsHighResolution" :bool :static))
(defclr-type "System.Random" () ("_state" :u8))

;;; ---- the static classes -----------------------------------------------------------------------------------------

(defclr-type "System.Math" (:flags (:abstract :sealed)))
(defclr-type "System.MathF" (:flags (:abstract :sealed)))
(defclr-type "System.Numerics.BitOperations" (:flags (:abstract :sealed)))
(defclr-type "System.Convert" (:flags (:abstract :sealed)))
(defclr-type "System.BitConverter" (:flags (:abstract :sealed)) ("IsLittleEndian" :bool :static))
(defclr-type "System.Environment" (:flags (:abstract :sealed)) ("_exitCode" :i4 :static))
(defclr-type "System.GC" (:flags (:abstract :sealed)))
(defclr-type "System.WeakReference" (:flags (:finalizer)) ("_handle" :u4) ("_long" :bool))
(defclr-type "System.WeakReference`1" (:flags (:sealed :finalizer)) ("_handle" :u4))
(defclr-type "System.Buffer" (:flags (:abstract :sealed)))
(defclr-type "System.Activator" (:flags (:abstract :sealed)))
(defclr-type "System.Diagnostics.Debug" (:flags (:abstract :sealed)))

;;; ---- reflection -------------------------------------------------------------------------------------------------

(defclr-type "System.RuntimeTypeHandle" (:flags (:value :sealed)) ("_value" :i))
(defclr-type "System.RuntimeFieldHandle" (:flags (:value :sealed)) ("_value" :i))
(defclr-type "System.RuntimeMethodHandle" (:flags (:value :sealed)) ("_value" :i))
(defclr-type "System.Reflection.MemberInfo" (:flags (:abstract)))
(defclr-type "System.Type" (:parent "System.Reflection.MemberInfo" :flags (:abstract)))
(defclr-type "System.RuntimeType" (:parent "System.Type" :flags (:sealed)) ("_record" :u4))
(defclr-type "System.Reflection.MethodBase" (:parent "System.Reflection.MemberInfo" :flags (:abstract)) ("_record" :u4))
(defclr-type "System.Reflection.MethodInfo" (:parent "System.Reflection.MethodBase"))
(defclr-type "System.Reflection.ConstructorInfo" (:parent "System.Reflection.MethodBase"))
(defclr-type "System.Reflection.FieldInfo" (:parent "System.Reflection.MemberInfo") ("_record" :u4))
(defclr-type "System.Runtime.CompilerServices.RuntimeHelpers" (:flags (:abstract :sealed)))

;;; ---- threads ----------------------------------------------------------------------------------------------------

(defclr-type "System.Threading.Thread" (:flags (:sealed))
  ("_start" "System.Delegate") ("_parameter" :object) ("_number" :i4) ("_id" :i4) ("_state" :i4) ("_name" :string)
  ("_background" :bool))
(defclr-type "System.Threading.Monitor" (:flags (:abstract :sealed)))
(defclr-type "System.Threading.Interlocked" (:flags (:abstract :sealed)))
(defclr-type "System.Threading.Volatile" (:flags (:abstract :sealed)))
(defclr-type "System.Threading.ThreadPool" (:flags (:abstract :sealed)))
(defclr-type "System.Threading.WaitHandle" (:flags (:abstract) :ifaces ("System.IDisposable"))
  ("_set" :i4) ("_auto" :bool))
(defclr-type "System.Threading.EventWaitHandle" (:parent "System.Threading.WaitHandle"))
(defclr-type "System.Threading.ManualResetEvent" (:parent "System.Threading.EventWaitHandle" :flags (:sealed)))
(defclr-type "System.Threading.AutoResetEvent" (:parent "System.Threading.EventWaitHandle" :flags (:sealed)))
(defclr-type "System.Threading.CancellationTokenSource" (:ifaces ("System.IDisposable")) ("_canceled" :bool))
(defclr-type "System.Threading.CancellationToken" (:flags (:value :sealed))
  ("_source" "System.Threading.CancellationTokenSource"))
(defclr-type "System.Threading.Tasks.Task" (:ifaces ("System.IDisposable"))
  ("_status" :i4) ("_exception" "System.Exception") ("_action" "System.Delegate") ("_state" :object) ("_id" :i4)
  ("_kind" :i4) ("_until" :i8)
  ("_ids" :i4 :static))
(defclr-type "System.Threading.Tasks.Task`1" (:parent "System.Threading.Tasks.Task") ("_result" (:var 0)))
(defclr-type "System.Threading.Tasks.TaskCompletionSource`1" () ("_task" (:inst "System.Threading.Tasks.Task`1" (:var 0))))
(defclr-type "System.Runtime.CompilerServices.INotifyCompletion" (:flags (:interface :abstract)))
(defclr-type "System.Runtime.CompilerServices.ICriticalNotifyCompletion"
    (:flags (:interface :abstract) :ifaces ("System.Runtime.CompilerServices.INotifyCompletion")))
(defclr-type "System.Runtime.CompilerServices.IAsyncStateMachine" (:flags (:interface :abstract)))
(defclr-type "System.Runtime.CompilerServices.TaskAwaiter"
    (:flags (:value :sealed) :ifaces ("System.Runtime.CompilerServices.ICriticalNotifyCompletion"))
  ("_task" "System.Threading.Tasks.Task"))
(defclr-type "System.Runtime.CompilerServices.TaskAwaiter`1"
    (:flags (:value :sealed) :ifaces ("System.Runtime.CompilerServices.ICriticalNotifyCompletion"))
  ("_task" (:inst "System.Threading.Tasks.Task`1" (:var 0))))
(defclr-type "System.Runtime.CompilerServices.ConfiguredTaskAwaitable" (:flags (:value :sealed)) ("_task" "System.Threading.Tasks.Task"))
(defclr-type "System.Runtime.CompilerServices.ConfiguredTaskAwaitable+ConfiguredTaskAwaiter"
    (:flags (:value :sealed) :ifaces ("System.Runtime.CompilerServices.ICriticalNotifyCompletion"))
  ("_task" "System.Threading.Tasks.Task"))
(defclr-type "System.Runtime.CompilerServices.ConfiguredTaskAwaitable`1" (:flags (:value :sealed))
  ("_task" (:inst "System.Threading.Tasks.Task`1" (:var 0))))
(defclr-type "System.Runtime.CompilerServices.ConfiguredTaskAwaitable`1+ConfiguredTaskAwaiter"
    (:flags (:value :sealed) :ifaces ("System.Runtime.CompilerServices.ICriticalNotifyCompletion"))
  ("_task" (:inst "System.Threading.Tasks.Task`1" (:var 0))))
(defclr-type "System.Runtime.CompilerServices.AsyncTaskMethodBuilder" (:flags (:value :sealed))
  ("_task" "System.Threading.Tasks.Task"))
(defclr-type "System.Runtime.CompilerServices.AsyncTaskMethodBuilder`1" (:flags (:value :sealed))
  ("_task" (:inst "System.Threading.Tasks.Task`1" (:var 0))))
(defclr-type "System.Runtime.CompilerServices.AsyncVoidMethodBuilder" (:flags (:value :sealed))
  ("_task" "System.Threading.Tasks.Task"))

;;; ---- interop ----------------------------------------------------------------------------------------------------

(defclr-type "System.Runtime.InteropServices.Marshal" (:flags (:abstract :sealed)) ("_lastError" :i4 :static))
(defclr-type "System.Runtime.InteropServices.GCHandle" (:flags (:value :sealed)) ("_handle" :i))
(defclr-type "System.Runtime.InteropServices.MemoryMarshal" (:flags (:abstract :sealed)))
(defclr-type "System.Runtime.CompilerServices.Unsafe" (:flags (:abstract :sealed)))

;;; ---- vectors ----------------------------------------------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *vec-types*
    ;; the static class, the struct, its 64-bit words. Vector`1 has 16 bytes, the least that .NET gives it
    '(("System.Runtime.Intrinsics.Vector64" "System.Runtime.Intrinsics.Vector64`1" 1)
      ("System.Runtime.Intrinsics.Vector128" "System.Runtime.Intrinsics.Vector128`1" 2)
      ("System.Runtime.Intrinsics.Vector256" "System.Runtime.Intrinsics.Vector256`1" 4)
      ("System.Runtime.Intrinsics.Vector512" "System.Runtime.Intrinsics.Vector512`1" 8)
      ("System.Numerics.Vector" "System.Numerics.Vector`1" 2)))
  (defparameter *no-cpu-classes*
    ;; the classes of one processor, each of which only says that it is not there
    (append (loop for n in '("X86Base" "Sse" "Sse2" "Sse3" "Ssse3" "Sse41" "Sse42" "Avx" "Avx2" "Bmi1" "Bmi2" "Fma"
                             "Lzcnt" "Popcnt" "Aes" "Pclmulqdq")
                  collect (format nil "System.Runtime.Intrinsics.X86.~A" n)
                  collect (format nil "System.Runtime.Intrinsics.X86.~A+X64" n))
            (loop for n in '("ArmBase" "AdvSimd" "Aes" "Crc32" "Dp" "Rdm" "Sha1" "Sha256")
                  collect (format nil "System.Runtime.Intrinsics.Arm.~A" n)
                  collect (format nil "System.Runtime.Intrinsics.Arm.~A+Arm64" n)))))
(defmacro defclr-vector-types ()
  `(progn
     ,@(loop for (class struct words) in *vec-types*
             collect `(defclr-type ,class (:flags (:abstract :sealed)))
             collect `(defclr-type ,struct (:flags (:value :sealed))
                        ,@(loop for i below words collect (list (format nil "_~D" i) :u8))))
     ,@(loop for c in *no-cpu-classes* collect `(defclr-type ,c (:flags (:abstract))))
     ,@(loop for (name . fields) in '(("System.Numerics.Vector2" "X" "Y") ("System.Numerics.Vector3" "X" "Y" "Z")
                                      ("System.Numerics.Vector4" "X" "Y" "Z" "W"))
             collect `(defclr-type ,name (:flags (:value :sealed) :ifaces ((:inst "System.IEquatable`1" ,name)))
                        ,@(loop for f in fields collect (list f :r4))))))
(defclr-vector-types)

;;; ---- attributes that compilers put in an image; nothing reads them, a program may ask for the type --------------

(defmacro defclr-attributes (&rest names)
  `(progn ,@(loop for n in names collect `(defclr-type ,n (:parent "System.Attribute")))))
(defclr-attributes "System.FlagsAttribute" "System.ObsoleteAttribute" "System.SerializableAttribute"
  "System.ThreadStaticAttribute" "System.STAThreadAttribute" "System.MTAThreadAttribute" "System.ParamArrayAttribute"
  "System.AttributeUsageAttribute" "System.CLSCompliantAttribute" "System.Diagnostics.ConditionalAttribute"
  "System.Diagnostics.DebuggableAttribute" "System.Reflection.DefaultMemberAttribute"
  "System.Runtime.CompilerServices.CompilerGeneratedAttribute"
  "System.Runtime.CompilerServices.ExtensionAttribute" "System.Runtime.CompilerServices.CompilationRelaxationsAttribute"
  "System.Runtime.CompilerServices.RuntimeCompatibilityAttribute"
  "System.Runtime.CompilerServices.IsReadOnlyAttribute" "System.Runtime.CompilerServices.IsByRefLikeAttribute"
  "System.Runtime.CompilerServices.NullableAttribute" "System.Runtime.CompilerServices.NullableContextAttribute"
  "System.Runtime.CompilerServices.AsyncStateMachineAttribute"
  "System.Runtime.InteropServices.DllImportAttribute" "System.Runtime.InteropServices.StructLayoutAttribute"
  "System.Runtime.InteropServices.UnmanagedCallersOnlyAttribute" "System.Runtime.InteropServices.GuidAttribute"
  "System.Runtime.InteropServices.ComImportAttribute" "System.Runtime.InteropServices.InterfaceTypeAttribute"
  "System.Runtime.InteropServices.UnmanagedFunctionPointerAttribute")
