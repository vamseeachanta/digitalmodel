When a model defines multiple current data sets, SelectedCurrent indicates the data set being edited. ActiveCurrent identifies the selection applied in the model. These can differ, and this behaviour is consistent with older versions. The reason for the reported script change was not established; a previous model with only one current data set was suggested as a possible explanation.

You can find the following pointers in the API help document. :

![alt text](image.png) 

https://www.orcina.com/webhelp/OrcFxAPI/Default_Left.htm#StartTopic=html/Pythoninterface,Objectdata.htm|SkinName=Web%20Help


To report active current speed and direction, you could write something like this:

model = OrcFxAPI.Model(?filename.sim')
model['Environment'].SelectedCurrent = model['Environment'].ActiveCurrent # Set the selected current to be the active current
print(model['Environment'].RefCurrentSpeed, model['Environment'].RefCurrentDirection) # Print selected current speed and direction

Kind regards,
<vendor support engineer>

 
T :  +44(0)1229 584742
E :  [email removed]
W:  www.orcina.com
     


From: Vamsee Achanta [email removed] 
Sent: [date removed]
To: Orcina [email removed]
Subject: OrcFXAPI | V11.5 | Ref Current Speed

Dear Support Representative,

With version 11.5, RefCurrentSpeed with index 0 selects the first current data set and its properties rather than the active current. Is this expected, and how can the active current speed and direction be obtained?

![alt text](image-1.png)

Thank you,
Vamsee
