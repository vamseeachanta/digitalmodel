

## Summary

Based on casestudy results, 
each Xeon core has 2 threads. For 11 threads,
CPU utilization : 100% ()

RAM utilization : 20% (10 GB) ~ 1 GB per core (2 GB per core with safety factor of 2)

Way foreard
https://store.supermicro.com/us_en/customer/configurations/




## CPU Analysis 

CPU with single thread
https://www.intel.com/content/www/us/en/products/sku/240359/intel-xeon-6740e-processor-96m-cache-2-40-ghz/specifications.html

Intel® Xeon® Gold 6548Y+ Processor 32-Core 2.50GHz 60MB Cache - 5th Gen
Intel® Xeon® Gold 6548N Processor 32-Core 2.50GHz 60MB Cache - 5th Gen
Intel® Xeon® Platinum 8562Y+ Processor 32-Core 2.80GHz 60MB Cache - 5th Gen

![alt text](image-1.png)

## Casestudy


![alt text](xeon_12core.png)


### OS Communication with SuperMicro


Mark


Name:
Vamsee Achanta
E-mail:
[email removed]
What hardware assistance is required?
Configure/Quote for Server(s)
Please Enter Your Supermicro Server/Chassis SKU#? (If Applicable)
Supermicro 2U Mainstream SuperServer (SYS-621P-TR)

Show more
Mark 12:29 PM
At the time of the correspondence, the store advertised new GOLD systems shipping within 24 hours: https://store.supermicro.com/us_en/systems/gold-series.html
Hi Vamsee
Vamsee Achanta 12:30 PM
hello...
Mark 12:30 PM
What configuration is required?
Vamsee Achanta 12:30 PM
The requested configuration is listed below.
https://store.supermicro.com/us_en/configuration/view/index/?cid=1000339662&9803=
Mark 12:31 PM
Would like to know the ETA?
Vamsee Achanta 12:32 PM
does it come with a desktop OS that can be added to it
The server OS seems to be going into the roof
Mark 12:32 PM
Only Windows Server was offered.
Vamsee Achanta 12:32 PM
Where can a desktop operating system be purchased?
Mark 12:32 PM
Was there particular OS you would like to run?
Vamsee Achanta 12:33 PM
The latest Windows version was requested.
The requested operating system was the latest Windows release.
Mark 12:33 PM
Windows 11 pro?
Vamsee Achanta 12:33 PM
yes..
can you add it in?
or does it already come with it?
Mark 12:34 PM
This system hasn't been certified with Windows 11 pro
https://www.supermicro.com/en/support/resources/certification/SYS-621P-TR
image.png
but its possible it can work.
Availability required confirmation from the store.
Vamsee Achanta 12:35 PM
Confirmation was requested before a hardware order could be placed.
Mark 12:35 PM
Please give me a moment to do this.
Vamsee Achanta 12:35 PM
Can Windows 11 Pro be added to the order?
it is easy/economical to buy as a OEM ware..
why is the windows server software so costly at supermicro?
Mark 12:40 PM
The availability enquiry was awaiting a response.
Vamsee Achanta 12:40 PM
sure...
Mark 12:40 PM
The eStore configurator sets the price; support cannot change it.
Vamsee Achanta 12:40 PM
The pricing constraint was acknowledged.
Mark 12:42 PM
An update was still pending.
Vamsee Achanta 12:42 PM
ok sure..
Mark 12:42 PM
Would you like for me to email you back?
Vamsee Achanta 12:42 PM
Can you send an email to me?
yes please...
Mark 12:42 PM
at [email removed]?
Vamsee Achanta 12:42 PM
yes Mark. Thank you.
Mark 12:42 PM
An email update was offered once information became available.
What is the required order date?
Vamsee Achanta 12:43 PM
The outstanding questions concern compatibility and availability of Windows 11 Pro from the store.
Mark 12:43 PM
An update by email was confirmed.
Vamsee Achanta 12:43 PM
in 2 hours today..
The intended readiness date was the end of the following week.
should have done this homework 2 weeks ago.. Ohh well..
Read
Write a message…



Powered by




Powered by


### Communications - <vendor support engineer>

Vamsee

Availability of CPUs with only one thread per core was uncertain.

OrcaFlex will not automatically disable hyperthreading. But it can be disabled in the machine BIOS. You might prefer to configure OrcaFlex to default to use only a set number of threads. There is a registry setting that controls this:

Key: HKEY_LOCAL_MACHINE\Software\WOW6432Node\Orcina\OrcaFlex
Name: DefaultThreadCount
Type: DWORD

If this is not specified then the total number of logical processors as reported by the machine will be used.

Best regards,

<vendor support engineer>


From: Vamsee Achanta [email removed] 
Sent: [date removed]
To: Orcina [email removed]
Cc: <client engineer> [email removed]; <client engineer> [email removed]
Subject: RE: Go-by Hardware Configurations

Also is it better to directly get CPU which only allows 1 thread per core so it is a no brainer and no need to fiddle with anything?

Further questions arose as more configuration information became available.

Thank you,
Vamsee

From: Vamsee Achanta 
Sent: [date removed]
To: Orcina [email removed]
Cc: <client engineer> [email removed]
Subject: RE: Go-by Hardware Configurations

On the hyperthreading (2 threads per core) subject, did you find that 1 thread per core is faster? 

Does OrcaFlex disable hyperthreading automatically, or is a setting required in OrcaFlex or the operating system?

From: Orcina [email removed] 
Sent: [date removed]
To: Vamsee Achanta [email removed]
Cc: <client engineer> [email removed]
Subject: RE: Go-by Hardware Configurations

Vamsee

The vendor website provides the following information:

https://www.orcina.com/support/hardwarerequirements/
https://www.orcina.com/support/hardwarerequirements/benchmark/

Specifically, the benchmark program allows you to evaluate machines. If you have a hardware supplier that has machines to hand, then you may be able to get them to use the benchmark program on your behalf.

GPU isn't relevant for simulation performance because OrcaFlex simulations run on the CPU.

Throughput does not generally scale linearly with core count. Other factors, including memory performance, can limit scaling. The benchmark program indicates achievable throughput for the tested configuration.

Specific hardware guidance was unavailable because configurations change rapidly. More cores generally improve throughput when memory capacity and bandwidth are sufficient. Hyperthreading was reported to be generally unhelpful and was typically disabled.

Best regards,

<vendor support engineer>

From: Vamsee Achanta [email removed] 
Sent: [date removed]
To: Orcina [email removed]
Cc: <client engineer> [email removed]
Subject: RE: Go-by Hardware Configurations

Dear Support Team,

The workload consists of many parallel model variations. The initial expectation was that additional cores would increase throughput in proportion to core count.

GPU-versus-CPU benchmark results were requested to support compute sizing.

Thank you very much,
Vamsee

From: Vamsee Achanta 
Sent: [date removed]
To: Orcina [email removed]
Subject: Go-by Hardware Configurations

Dear Support Team,

Are typical hardware configurations available on the website or by email as a starting point for selection?

The link below was reviewed, but typical user configurations were requested before selection within a budget of USD 10,000 to USD 20,000.
OrcaFlex benchmark

Thank you very much,
Vamsee


## Resources

https://youtu.be/xJNkEzy3-O4?si=5Ia6y_Ae7faV-Ms5

https://www.orcina.com/support/hardwarerequirements/
https://www.orcina.com/support/hardwarerequirements/benchmark/
