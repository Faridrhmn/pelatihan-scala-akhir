package transactions

import anorm.*
import anorm.SqlParser.{get, scalar}
import anorm.SQL
import models.{Cart, CartCrafts, CartCraftsData, CartData, Crafts, CraftsData, Users, Transactions, TransactionsData}
import org.postgresql.util.PSQLException
import play.api.db.DBApi
import play.api.libs.json.{Json, OFormat}

import java.time.LocalDateTime
import javax.inject.Inject

case class Order(
    id_cart_crafts: Long,
    cart_id: Option[Long],
    crafts_id: Option[Long],
    qty: Long,
    unit_price: Long,
    total_price: Long
)

case class CartCraftsTransactions(
    id_cart_crafts: Long,
    cart_id: Option[Long],
    crafts_id: Option[Long],
    qty: Long,
    unit_price: Long,
    total_price: Long
)

case class CartTransactions(
    id_cart: Option[Long],
    user_id: Option[Long],
    price: Double,
    status: String,
    created_at: Option[LocalDateTime],
    updated_at: Option[LocalDateTime]
)

case class CraftsTransactions(
    id_crafts: Long,
    title: String,
    artist: Option[String],
    craft_type_id: Option[Long],
    description: Option[String],
    price: Long,
    image_url: Option[String],
    stock: Long
)

case class TransactionsTrx(
    id_transactions: Long,
    cart_id: Option[Long],
    cart_price: Option[Double],
    delivery_service_price: Double,
    total_price: Double,
    created_at: Option[LocalDateTime],
    updated_at: Option[LocalDateTime],
    cart: Option[Cart] = None
)

class OrderData @Inject (
    DBApi: DBApi,
    cartCraftsData: CartCraftsData,
    cartData: CartData,
    craftsData: CraftsData,
    transactionsData: TransactionsData
) {
  import cartData.cartFormat
  import craftsData.craftFormat
  import cartCraftsData.cartCraftsFormat
  import transactionsData.transactionsFormat
  private val db = DBApi.database("default")

  val cartCraftsParser: RowParser[CartCraftsTransactions] =
    (get[Long]("id_cart_crafts") ~
      get[Option[Long]]("cart_id") ~
      get[Option[Long]]("crafts_id") ~
      get[Long]("qty") ~
      get[Long]("unit_price") ~
      get[Long]("total_price")).map { case id_cart_crafts ~ cart_id ~ crafts_id ~ qty ~ unit_price ~ total_price =>
      CartCraftsTransactions(id_cart_crafts, cart_id, crafts_id, qty, unit_price, total_price)
    }

  val craftsParser: RowParser[CraftsTransactions] =
    (get[Long]("id_crafts") ~
      get[String]("title") ~
      get[Option[String]]("artist") ~
      get[Option[Long]]("craft_type_id") ~
      get[Option[String]]("description") ~
      get[Long]("price") ~
      get[Option[String]]("image_url") ~
      get[Long]("stock")).map {
      case id_crafts ~ title ~ artist ~ craft_type_id ~ description ~ price ~ image_url ~ stock =>
        CraftsTransactions(id_crafts, title, artist, craft_type_id, description, price, image_url, stock)
    }

  val cartParser: RowParser[CartTransactions] =
    (get[Option[Long]]("id_cart") ~
      get[Option[Long]]("user_id") ~
      get[Double]("price") ~
      get[String]("status") ~
      get[Option[LocalDateTime]]("created_at") ~
      get[Option[LocalDateTime]]("updated_at")).map {
      case id_cart ~ user_id ~ price ~ status ~ created_at ~ updated_at =>
        CartTransactions(id_cart, user_id, price, status, created_at, updated_at)
    }

  def addCartCraftsTransactions(cartCraftsTransactions: CartCraftsTransactions): (Option[Long], String) =
    db.withTransaction { implicit c =>
      var id: Option[Long] = None
      var message          = ""
      try {
        val cartId   = cartCraftsTransactions.cart_id.getOrElse(throw new Exception("Cart ID harus ada"))
        val craftsId = cartCraftsTransactions.crafts_id.getOrElse(throw new Exception("Crafts ID harus ada"))
        println(s"ID cart : $cartId")
        println(s"ID crafts : $craftsId")
//      tambah data di cartcrafts janlup total price hasil hitungan qty * unit price
//      lanjut update stok di crafts selain itu perlu update price di cart dengan menjumlahkan keseluruhan barang
//      kemudian jika ada proses delete maka stok akan bertambah

//      jadi total proses yang dilakukan saat melakukan add adalah
//      1. menambahkan insert ke cartcrafts (post)
//      2. update stock di crafts (dikurangi) (update) ==> lakukan pengecekan apakah stok lebih atau kurang jika kurang throw error
//      3. update price di cart (update)

//      OPEN CASE CRAFTS STOK BARANG
        val sqlGetCrafts: Option[CraftsTransactions] = SQL(
          """
          |SELECT * from crafts WHERE id_crafts = {id}
      """.stripMargin
        ).on("id" -> craftsId).as(craftsParser.singleOpt)

        val stok     = sqlGetCrafts.map(_.stock).getOrElse(0L)
        val harga    = sqlGetCrafts.map(_.price).getOrElse(0L)
        val sisaStok = stok - cartCraftsTransactions.qty
        println(s"isi dari stok : $stok")
        println(s"isi dari sisa stok : $sisaStok")
        if (sisaStok < 0) {
          throw new Exception("Stok tidak mencukupi")
        }
        val totalHarga = harga * cartCraftsTransactions.qty
        SQL("UPDATE crafts SET stock = {sisaStok} WHERE id_crafts = {crafts_id} ")
          .on("sisaStok" -> sisaStok, "crafts_id" -> craftsId)
          .executeUpdate()
//      CLOSE CASE CRAFTS

//      OPEN CASE CART
        val sqlGetCart: Option[CartTransactions] = SQL(
          """
          |SELECT * from cart WHERE id_cart = {id}
            """.stripMargin
        ).on("id" -> craftsId).as(cartParser.singleOpt)

//        val status = sqlGetCart.map(_.status).getOrElse("tidak ditemukan")
//        println(s"status=[$status]")
//        if (status != "active") {
//          throw new Exception("Status keranjang sudah ordered buat keranjang baru!")
//        }
        val hargaCart = sqlGetCart.map(_.price).getOrElse(0.0)
        val hargaD    = harga.toDouble
        val totalCart = hargaCart + hargaD

        SQL("UPDATE cart SET price = {total_price} WHERE id_cart = {cart_id} ")
          .on("total_price" -> totalCart, "cart_id" -> cartId)
          .executeUpdate()
//      CLOSE CASE CART

        val sqlQuery =
          s"""
           |INSERT INTO cart_crafts (cart_id, crafts_id, qty, unit_price, total_price)
           |VALUES ({cart_id}, {crafts_id}, {qty}, {unit_price}, {total_price}) """.stripMargin

        id = SQL(sqlQuery)
          .on(
            "cart_id"     -> cartCraftsTransactions.cart_id,
            "crafts_id"   -> cartCraftsTransactions.crafts_id,
            "qty"         -> cartCraftsTransactions.qty,
            "unit_price"  -> harga,
            "total_price" -> totalHarga
          )
          .executeInsert(SqlParser.scalar[Long].singleOpt)

      } catch {
        case e: PSQLException =>
          message = e.toString
          id = None
      }

      (id, message)
    }

  def updateCartCraftsTransactions(cartCraftsTransactions: CartCraftsTransactions): (Option[Long], String) =
    db.withTransaction { implicit c =>
      var id: Option[Long] = None
      var message          = ""
      try {
        val cartId       = cartCraftsTransactions.cart_id.getOrElse(throw new Exception("Cart ID harus ada"))
        val craftsId     = cartCraftsTransactions.crafts_id.getOrElse(throw new Exception("Crafts ID harus ada"))
        val cartCraftsId = cartCraftsTransactions.id_cart_crafts
        println(s"ID cart : $cartId")
        println(s"ID crafts : $craftsId")

        // kembalikan seperti semula duluuuu kayak delete cuman nda pake delete hehehe
        val sqlGetCartCrafts: Option[CartCraftsTransactions] = SQL(
          """
          |SELECT * from cart_crafts WHERE id_crafts = {id}
                    """.stripMargin
        ).on("id" -> cartCraftsId).as(cartCraftsParser.singleOpt)
        val cartIdDel      = sqlGetCartCrafts.map(_.cart_id).getOrElse(throw new Exception("Cart ID harus ada"))
        val craftsIdDel    = sqlGetCartCrafts.map(_.crafts_id).getOrElse(throw new Exception("Crafts ID harus ada"))
        val stokCartCraft  = sqlGetCartCrafts.map(_.qty).getOrElse(0L)
        val hargaCartCraft = sqlGetCartCrafts.map(_.total_price).getOrElse(0L)

        //      OPEN CASE CRAFTS STOK BARANG
        val sqlGetCrafts: Option[CraftsTransactions] = SQL(
          """
          |SELECT * from crafts WHERE id_crafts = {id}
              """.stripMargin
        ).on("id" -> craftsId).as(craftsParser.singleOpt)

        val stokCrafts  = sqlGetCrafts.map(_.stock).getOrElse(0L)
        val hargaCrafts = sqlGetCrafts.map(_.price).getOrElse(0L)
        val totalStok   = stokCrafts + stokCartCraft
        if (totalStok > stokCartCraft) {
          println(s"Stok berhasil ditambahkan dengan total : $totalStok")
        }
        SQL("UPDATE crafts SET stock = {totalStok} WHERE id_crafts = {crafts_id} ")
          .on("totalStok" -> totalStok, "crafts_id" -> craftsId)
          .executeUpdate()
        //      CLOSE CASE CRAFTS

        //      OPEN CASE CART
        val sqlGetCart: Option[CartTransactions] = SQL(
          """
          |SELECT * from cart WHERE id_cart = {id}
                    """.stripMargin
        ).on("id" -> craftsId).as(cartParser.singleOpt)

        val hargaCartDel = sqlGetCart.map(_.price).getOrElse(0.0)
        val totalPrice   = hargaCartDel - hargaCartCraft
        if (totalPrice > hargaCartCraft) {
          println(s"Harga berhasil diperbarui dengan total : $totalPrice")
        }
        SQL("UPDATE cart SET price = {total_price} WHERE id_cart = {cart_id} ")
          .on("total_price" -> totalPrice, "cart_id" -> cartId)
          .executeUpdate()
        //      CLOSE CASE CART

        // baru lakukan update harga / stok dsb seperti insert tapi ubah ke update

        //      OPEN CASE CRAFTS STOK BARANG
        val sqlGetCraftsNew: Option[CraftsTransactions] = SQL(
          """
          |SELECT * from crafts WHERE id_crafts = {id}
        """.stripMargin
        ).on("id" -> craftsId).as(craftsParser.singleOpt)

        val stok     = sqlGetCraftsNew.map(_.stock).getOrElse(0L)
        val harga    = sqlGetCraftsNew.map(_.price).getOrElse(0L)
        val sisaStok = stok - cartCraftsTransactions.qty
        if (sisaStok < 0) {
          throw new Exception("Stok tidak mencukupi")
        }
        val totalHarga = harga * cartCraftsTransactions.qty
        SQL("UPDATE crafts SET stock = {sisaStok} WHERE id_crafts = {crafts_id} ")
          .on("sisaStok" -> sisaStok, "crafts_id" -> craftsId)
          .executeUpdate()
        //      CLOSE CASE CRAFTS

        //      OPEN CASE CART
        val sqlGetCartNew: Option[CartTransactions] = SQL(
          """
          |SELECT * from cart WHERE id_cart = {id}
              """.stripMargin
        ).on("id" -> craftsId).as(cartParser.singleOpt)

        val status = sqlGetCart.map(_.status).getOrElse("tidak ditemukan")
        if (status != "active") {
          throw new Exception("Status keranjang sudah ordered buat keranjang baru!")
        }
        val hargaCart                  = sqlGetCart.map(_.price).getOrElse(0.0)
        val hargaD                     = harga.toDouble
        val totalCart                  = hargaCart + hargaD
        val updatedTime: LocalDateTime = LocalDateTime.now()
        SQL("UPDATE cart SET price = {total_price}, updated_at = {updated_at} WHERE id_cart = {cart_id} ")
          .on("total_price" -> totalCart, "updated_at" -> updatedTime, "cart_id" -> cartId)
          .executeUpdate()
        //      CLOSE CASE CART

        // UPDATEEEE
        SQL(
          "UPDATE cart_crafts SET cart_id = {cart_id}, crafts_id = {crafts_id}, qty = {qty}, unit_price = {unit_price}, total_price = {total_price} WHERE id_cart_crafts = {id_cart_crafts} "
        )
          .on(
            "cart_id"        -> cartCraftsTransactions.cart_id,
            "crafts_id"      -> cartCraftsTransactions.crafts_id,
            "qty"            -> cartCraftsTransactions.qty,
            "unit_price"     -> harga,
            "total_price"    -> totalHarga,
            "id_cart_crafts" -> cartCraftsTransactions.id_cart_crafts
          )
          .executeUpdate()

        message = "Berhasil update!"

      } catch {
        case e: PSQLException =>
          message = e.toString
          id = None
      }

      (id, message)
    }

  def deleteCartCraftsTransactions(idC: Long): (Option[Long]) = db.withTransaction { implicit c =>
    var id: Option[Long] = None
    var message          = ""
    try {
      val sqlGetCartCrafts: Option[CartCraftsTransactions] = SQL(
        """
          |SELECT * from cart_crafts WHERE id_cart_crafts = {id}
              """.stripMargin
      ).on("id" -> idC).as(cartCraftsParser.singleOpt)
      println(s"sqlGetCartCrafts = $sqlGetCartCrafts")
      val cartId         = sqlGetCartCrafts.map(_.cart_id).getOrElse(throw new Exception("Cart ID harus ada"))
      val craftsId       = sqlGetCartCrafts.map(_.crafts_id).getOrElse(throw new Exception("Crafts ID harus ada"))
      val stokCartCraft  = sqlGetCartCrafts.map(_.qty).getOrElse(0L)
      val hargaCartCraft = sqlGetCartCrafts.map(_.total_price).getOrElse(0L)

      println(s"ID cart : $cartId")
      println(s"ID crafts : $craftsId")
      //      kembalikan stok crafts
      //      kurangi total harga di cart

      //      OPEN CASE CRAFTS STOK BARANG
      val sqlGetCrafts: Option[CraftsTransactions] = SQL(
        """
          |SELECT * from crafts WHERE id_crafts = {id}
        """.stripMargin
      ).on("id" -> craftsId.get).as(craftsParser.singleOpt)

      val stokCrafts  = sqlGetCrafts.map(_.stock).getOrElse(0L)
      val hargaCrafts = sqlGetCrafts.map(_.price).getOrElse(0L)
      val totalStok   = stokCrafts + stokCartCraft
      if (totalStok > stokCartCraft) {
        println(s"Stok berhasil ditambahkan dengan total : $totalStok")
      }
      SQL("UPDATE crafts SET stock = {totalStok} WHERE id_crafts = {crafts_id} ")
        .on("totalStok" -> totalStok, "crafts_id" -> craftsId.get)
        .executeUpdate()
      //      CLOSE CASE CRAFTS

      //      OPEN CASE CART
      val sqlGetCart: Option[CartTransactions] = SQL(
        """
          |SELECT * from cart WHERE id_cart = {id}
              """.stripMargin
      ).on("id" -> cartId.get).as(cartParser.singleOpt)

      val hargaCart  = sqlGetCart.map(_.price).getOrElse(0.0)
      val totalPrice = hargaCart - hargaCartCraft
      if (totalPrice > hargaCartCraft) {
        println(s"Harga berhasil diperbarui dengan total : $totalPrice")
      }
      SQL("UPDATE cart SET price = {total_price} WHERE id_cart = {cart_id} ")
        .on("total_price" -> totalPrice, "cart_id" -> cartId.get)
        .executeUpdate()
      //      CLOSE CASE CART

      val sqlDeleteCartCrafts =
        """
          |DELETE FROM cart_crafts
          |WHERE id_cart_crafts = {id}
              """.stripMargin

      SQL(sqlDeleteCartCrafts)
        .on("id" -> idC)
        .executeUpdate()

      id = Some(idC)

    } catch {
      case e: PSQLException =>
        message = e.toString
        id = None
    }

    (id)
  }

  def buyCart(id: Long): (Option[Long]) = db.withTransaction { implicit c =>
    var id: Option[Long] = None
    var message          = ""

    try {
      val sqlGetCart: Option[CartTransactions] = SQL(
        """
          |SELECT * from cart WHERE id_cart = {id}
                    """.stripMargin
      ).on("id" -> id).as(cartParser.singleOpt)
      val status = sqlGetCart.map(_.status).getOrElse("tidak ditemukan")
      if (status != "active") {
        throw new Exception("Status keranjang sudah ordered buat keranjang baru!")
      }
      val hargaCart            = sqlGetCart.map(_.price).getOrElse(0.0)
      val jasaKirim: Double    = 10000.0
      val totalSeluruh: Double = jasaKirim + hargaCart

      val sqlTransactions =
        s"""
           |INSERT INTO transactions (cart_id, cart_price, delivery_service_price, total_price)
           |VALUES ({cart_id}, {cart_price}, {delivery_service_price}, {total_price}) """.stripMargin

      id = SQL(sqlTransactions)
        .on(
          "cart_id"                -> id,
          "cart_price"             -> hargaCart,
          "delivery_service_price" -> jasaKirim,
          "total_price"            -> totalSeluruh
        )
        .executeInsert(SqlParser.scalar[Long].singleOpt)

      SQL("UPDATE cart SET status = 'ordered' WHERE id_cart = {cart_id} ")
        .on("cart_id" -> id)
        .executeUpdate()
    } catch {
      case e: PSQLException =>
        message = e.getMessage
        id = None
    }
    (id)
  }

}
