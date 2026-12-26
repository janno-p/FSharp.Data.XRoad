# FSharp.Data.XRoad

FSharp.Data.XRoad helps F# applications discover X-Road services, read their descriptions, and call them through a security server.

## Language

### Participants and roles

**X-Road instance**:
An X-Road network with its own identifying code, such as `EE` or `ee-dev`.

**Member class**:
A category of participants in an **X-Road instance**, such as `GOV` or `BUSINESS`.

**Member**:
A participant registered in an **X-Road instance**. Its member code is unique within its **Member class**.

**Subsystem**:
A part of a **Member**’s information system with its own X-Road identity. Its subsystem code is unique within that **Member**.

**Client**:
The **Member** or **Subsystem** that initiates a **Service call**. Its client identifier is a **Member identifier** or a **Subsystem identifier**.

**Producer**:
The **Member** or **Subsystem** that offers an **X-Road service**. The same participant can act as a **Client** in another **Service call**.
_Avoid_: Service owner, service provider

**Security server**:
An X-Road gateway that relays messages on behalf of a **Client** or **Producer**.

### Services and identifiers

**Member identifier**:
The combination of an **X-Road instance** code, a **Member class**, and a member code, as in `MEMBER:EE/BUSINESS/123456789`.

**Subsystem identifier**:
The same three components as a **Member identifier** plus a subsystem code, as in `SUBSYSTEM:EE/BUSINESS/123456789/highsecurity`.

**X-Road service**:
An action that a **Producer** makes available to a **Client** through X-Road.

**Service code**:
The name that a **Producer** assigns to an **X-Road service**. For SOAP calls, it matches the **Operation** name.

**Service version**:
An optional label, such as `v1`, that distinguishes incompatible versions of an **X-Road service**.

**Service identifier**:
The identity of the **Producer** together with the **Service code** and optional **Service version**. For example, `SERVICE:EE/BUSINESS/123456789/highsecurity/getSecureData/v1` identifies version `v1` of `getSecureData` on the `highsecurity` **Subsystem**.

**Central service**:
An **X-Road service** that a **Client** can identify by **X-Road instance** and **Service code** alone, as in `CENTRALSERVICE:EE/populationRegister_personData`.

### Discovery and service descriptions

**Service discovery**:
The process of finding **X-Road services** through a **Security server**. Within an **X-Road instance**, `listClients` lists **Members** and **Subsystems**, and `listCentralServices` lists **Central services**.

**Meta service**:
An **X-Road service** that describes other services. `listMethods` lists a **Producer**’s **X-Road services**, and `getWsdl` returns a **Service description** as an **Attachment**.

**Service description**:
A Web Services Description Language (WSDL) document that describes a **Producer**’s **Operations**, their messages, and the available **Service ports**.
_Avoid_: Producer description

**WSDL service**:
A named group of **Service ports** in a **Service description**. One WSDL service can cover several **X-Road services**.

**Service port**:
A named endpoint in a **WSDL service**. It specifies a **SOAP binding** and can include a default address.

**Operation**:
A named action with a request and a response in a **Service description**. For example, the **WSDL service** `testService` exposes the operation `helloService` through the **Service port** `testServicePort`.
_Avoid_: Method

**SOAP binding**:
The rules that specify which parts of an **Operation**’s messages go in the SOAP header, the **SOAP body**, or separate **Attachments**.

### Service calls

**Service call**:
A single request from a **Client** to an **X-Road service** and the corresponding response.

**X-Road header**:
The X-Road fields in a SOAP header. They include the identity of the **Client**, the **Service identifier**, the **Message ID**, and the **Protocol version**.

**Protocol version**:
The version of the X-Road message format. A **Service call** can use protocol version `4.0` and **Service version** `v1`.

**Message ID**:
The unique identifier in the **X-Road header** that links a request to its response.
_Avoid_: Request ID

**User ID**:
The identifier of the person whose action prompted the **Client** to make a **Service call**.

**Issue**:
A reference in the **X-Road header** to the application, case, or document that prompted a **Service call**.

**Request hash**:
A digest of the original SOAP request. The **Producer**’s **Security server** adds it to the response’s **X-Road header**.

**SOAP body**:
The part of a SOAP message that carries an **Operation**’s input, result, or fault.

**X-Road fault**:
An error that a **Producer** reports inside an **Operation**’s response with the fields `faultCode` and `faultString`.

**SOAP fault**:
An error in a `Fault` element directly inside the **SOAP body**.

### Message content

**XML schema**:
The rules for the elements, attributes, and values in an **Operation**’s request and response. A **Service description** can include these rules or refer to an external XSD file.

**Optional element**:
An element that the sender can omit from a message. The **XML schema** marks it with `minOccurs="0"`.

**Nillable element**:
An element that can appear with `xsi:nil="true"` to indicate that it has no value. A required element can be nillable.

**Omitted element**:
An element that the sender leaves out of a particular message. For example, if `score` is an **Optional element**, `<request/>` omits it.

**Nil element**:
A **Nillable element** that the sender includes without a value, as in `<request><score xsi:nil="true"/></request>`. If `score` is also an **Optional element**, the sender can omit it, send it as nil, or supply a value such as `0`.

**Absent UTC offset**:
The sender supplies a date or time in the **SOAP body** without `Z` or a numeric offset. For example, `2026-07-01T09:00:00` leaves the offset unspecified, while `2026-07-01T09:00:00Z` specifies UTC.

**Multipart message**:
A request or response with the SOAP envelope in one MIME part and each **Attachment** in a separate part.

**Attachment**:
A file or other binary content that travels alongside the SOAP envelope in a **Multipart message**.

**Attachment reference**:
A link from the **SOAP body** to an **Attachment** by its content ID. A link such as `cid:test-id` appears as text in an element of type `swaRef` or as the `href` attribute of `xop:Include`.
