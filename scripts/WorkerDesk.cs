using System;
using System.IO;
using System.Text;
using System.ComponentModel;
using System.Diagnostics;
using System.Collections.Generic;
using System.Runtime.InteropServices;
namespace Study24 {
  // Дочерний процесс и его отдельный рабочий стол. Рабочий стол пользователя не переключается.
  public sealed class WorkerDesk : IDisposable {
    [StructLayout(LayoutKind.Sequential, CharSet = CharSet.Unicode)]
    struct STARTUPINFO {
      internal int cb;
      internal string reserved,desktop,title;
      internal int x,y,cx,cy,xb,yb,attr,flags;
      internal short show,cbReserved;
      internal IntPtr data,hIn,hOut,hErr;
    }
    [StructLayout(LayoutKind.Sequential)]
    struct PROCESS_INFORMATION {internal IntPtr process,thread; internal int pid,tid;}
    [DllImport("user32.dll",CharSet=CharSet.Unicode,SetLastError=true)]
    static extern IntPtr CreateDesktopW(string name,string device,IntPtr mode,uint flags,uint access,IntPtr sa);
    [DllImport("user32.dll")]
    static extern bool CloseDesktop(IntPtr desk);
    [DllImport("user32.dll")]
    static extern IntPtr GetThreadDesktop(uint id);
    [DllImport("kernel32.dll")]
    static extern uint GetCurrentThreadId();
    [DllImport("user32.dll",CharSet=CharSet.Unicode,SetLastError=true)]
    static extern bool GetUserObjectInformationW(IntPtr obj,int index,StringBuilder buffer,int bytes,out int needed);
    [DllImport("kernel32.dll",CharSet=CharSet.Unicode,SetLastError=true)]
    static extern bool CreateProcessW(string exe,StringBuilder args,IntPtr procAttr,IntPtr threadAttr,
      bool inherit,int flags,IntPtr env,string cwd,ref STARTUPINFO si,out PROCESS_INFORMATION pi);
    [DllImport("kernel32.dll")] static extern bool CloseHandle(IntPtr h);
    [DllImport("kernel32.dll")] static extern uint WaitForSingleObject(IntPtr h,uint ms);
    [DllImport("kernel32.dll")] static extern bool GetExitCodeProcess(IntPtr h,out uint code);
    [DllImport("user32.dll")] static extern bool EnumDesktopWindows(IntPtr desk,WindowCallback cb, IntPtr param);
    [DllImport("user32.dll")] static extern uint GetWindowThreadProcessId(IntPtr h,out int pid);
    [DllImport("user32.dll",CharSet=CharSet.Unicode)] static extern int GetWindowTextW(IntPtr h,StringBuilder name,int n);
    [DllImport("user32.dll",CharSet=CharSet.Unicode)] static extern int GetClassNameW(IntPtr h,StringBuilder name,int n);
    [DllImport("user32.dll")] static extern bool IsWindowVisible(IntPtr hwnd);
    delegate bool WindowCallback(IntPtr hwnd,IntPtr arg);
    IntPtr desk;
    public string Name { get; private set; }
    public WorkerDesk(){
      Name="LiraJob_"+Guid.NewGuid().ToString("N");
      desk=CreateDesktopW(Name,null,IntPtr.Zero,0,0xC3,IntPtr.Zero);
      if(desk==IntPtr.Zero) throw new Win32Exception(Marshal.GetLastWin32Error());
    }
    public void Dispose(){
      if(desk!=IntPtr.Zero){CloseDesktop(desk);desk=IntPtr.Zero;}
    }
    public static string Current(){
      var name=new StringBuilder(512);int needed;
      if(!GetUserObjectInformationW(GetThreadDesktop(GetCurrentThreadId()),2,name,name.Capacity*2,out needed))
        throw new Win32Exception(Marshal.GetLastWin32Error());
      return name.ToString();
    }
    public static string[] Windows(){
      if(!Current().StartsWith("LiraJob_",StringComparison.Ordinal))throw new InvalidOperationException();
      return ListWindows(GetThreadDesktop(GetCurrentThreadId()));
    }
    public string[] ChildWindows(){return ListWindows(desk);}
    static string[] ListWindows(IntPtr desk){
      var list=new List<string>();
      EnumDesktopWindows(desk,delegate(IntPtr hwnd,IntPtr arg){
        int id;GetWindowThreadProcessId(hwnd,out id);
        var title=new StringBuilder(260);var cls=new StringBuilder(128);
        GetWindowTextW(hwnd,title,title.Capacity);
        GetClassNameW(hwnd,cls,cls.Capacity);
        if(IsWindowVisible(hwnd) || title.ToString().Contains("2024")) list.Add(id+"|"+cls.ToString()+"|"+title.ToString());
        return true;
      },IntPtr.Zero);
      return list.ToArray();
    }
    public uint Run(string pwsh,string script,string file,string dir,long seconds){
      if(desk==IntPtr.Zero)throw new ObjectDisposedException("WorkerDesk");
      var si=new STARTUPINFO();si.cb=Marshal.SizeOf(si);si.desktop=Name;
      si.flags=1;si.show=0;
      PROCESS_INFORMATION pi;
      foreach(var value in new[]{pwsh,script,file,dir}){
        if(!Path.IsPathFullyQualified(value)||value.Contains("\""))throw new ArgumentException("Expected full path");
      }
      if(!String.Equals(Path.GetFileName(pwsh),"pwsh.exe",StringComparison.OrdinalIgnoreCase) || Path.GetFileName(script)!="worker.ps1")
        throw new ArgumentException("Ожидался обработчик навыка ЛИРА в PowerShell 7.");
      var command=new StringBuilder("\""+pwsh+"\" -NoLogo -NoProfile -NonInteractive -File \""+script+"\" -JobFile \""+file+"\"");
      if(!CreateProcessW(pwsh,command,IntPtr.Zero,IntPtr.Zero,false,0x08000000,IntPtr.Zero,dir,ref si,out pi))
        throw new Win32Exception(Marshal.GetLastWin32Error());
      try{
        uint wait=WaitForSingleObject(pi.process,(uint)Math.Min(4294967294L,seconds*1000L));
        if(wait==258)throw new TimeoutException("Истекло ожидание исполнителя, проверьте состояние операции.");
        uint code; if(wait!=0 || !GetExitCodeProcess(pi.process,out code))throw new Win32Exception(Marshal.GetLastWin32Error());
        return code;
      }finally{ CloseHandle(pi.thread); CloseHandle(pi.process); }
    }
  }
}
