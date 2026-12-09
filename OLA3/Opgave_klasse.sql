SELECT * FROM products

describe products

select productname, unitprice, unitsinstock from products

select * from products where unitprice > 50
order by unitprice

select * from products where unitprice between 20 and 50
order by unitprice

select * from products where unitprice < 30 and unitsinstock > 50

select * from customers where country in ("Denmark", "Sweden", "Norway")

-- cheese findes ikke
select * from products where productname like "Cheese"

select * from customers where region is null

select * from customers where region is not null

select distinct country from customers

select * from products
order by unitprice desc

select * from products
order by productname asc

select * from products
order by unitprice desc
limit 10

select min(unitprice) as "minimum pris", 
max(unitprice) as "maximum pris", 
round(avg(unitprice),2) as "gennemsnitlig pris" from products 

select unitprice, unitsinstock, unitprice*unitsinstock as "total_værdi" from products
order by total_værdi desc

select sum(unitprice*unitsinstock) as "sum" from products

select country, count(companyname) as "count" from customers
group by country
order by count(companyname) desc

select country, count(companyname) as "count" from customers
group by country
having count(companyname) > 5


-- joins 
select categoryname, productname ,productid,(unitprice * unitsinstock) as samlet_lagervaerdi 
from products p 
inner join categories ca on ca.categoryid= p.categoryid
order by samlet_lagervaerdi Desc;

select categoryname, productname ,productid,(unitprice * unitsinstock) as samlet_lagervaerdi 
from products p, categories ca 
where ca.categoryid= p.categoryid
order by samlet_lagervaerdi Desc;

select productname, unitprice, companyname, country
from products p, suppliers s 
where p.supplierid = s.supplierid 

select orderid, orderdate, companyname, country
from orders o, customers c 
where c.customerid = o.customerid 

SELECT orderid, orderdate, companyname
from orders o, customers c 
where c.customerid = o.customerid 
and o.orderdate BETWEEN "1997-01-01" and "1997-12-31";

select	orderid, firstname, lastname
from employees e, orders o 
where e.employeeid = o.employeeid 

select productname,od.orderid, p.unitprice unitprice, quantity, discount
from order_details od , products p 
where od.productid = p.productid and od.orderid = "10248";

# Shipvia er det samme som shipvia
select orderid, orderdate, shippeddate, o.shipvia 
from orders o, shippers s 
where s.shipperid = o.shipvia 

select productname, categoryname, companyname, country, unitprice
from products p , categories c, suppliers s 
where c.categoryid = p.categoryid and p.supplierid= s.supplierid 

SELECT orderdate, o.customerid, contactname
from customers c , orders o 
where c.customerid = o.customerid and o.orderdate = 



SELECT c.companyname, o.orderdate FROM orders o 
RIGHT JOIN  customers c  on o.customerid = c.customerid  
and o.orderdate BETWEEN "1997-06-01" and "1997-06-30"
order by o.orderdate DESC 




